open Ears
module S = System_ast
module P = Product
module G = Generic
module Ts = Smt.Transition_system

type verdict =
  | Proved of Finding.proof_method
  | Violated of Finding.counterexample
  | Bounded of string

type result = {
  findings : Finding.finding list;
  evidence : Finding.evidence list;
  populations : (string * string list) list;
}

(* --- The proofs --- *)

let solver ctx = Z3.Solver.mk_solver ctx None

(* A call of a member's pure function is a value its contract allows *)
let unsat sym solver extra =
  Z3.Solver.push solver;
  Smt.Symbolic.add sym solver extra;
  let r = Z3.Solver.check solver [] in
  Z3.Solver.pop solver 1;
  r = UNSATISFIABLE

(* The largest set of the candidates that holds initially and is
   inductive: every transition from a state satisfying all of them
   preserves each *)
let inductive ts (candidates : Ast.expr list) =
  let sym = Ts.symbolic ts in
  let ctx = Smt.Symbolic.context sym in
  let lower st e = Smt.Symbolic.lower sym st [] e in
  let s = Smt.Symbolic.fresh_state sym ~tag:"ind" in
  let e = Ts.fresh_step ts ~tag:"ind" in
  let init = solver ctx in
  Smt.Symbolic.add sym init (Ts.init ts s :: Smt.Symbolic.domain_axioms sym s);
  let unsat = unsat sym in
  let initially =
    List.filter (fun c -> unsat init [ Z3.Boolean.mk_not ctx (lower s c) ]) candidates
  in
  let branches = List.filter Ts.changes_state (Ts.branches ts s e) in
  let rec fix kept =
    let pre = solver ctx in
    Smt.Symbolic.add sym pre
      ((Ts.well_formed ts e :: Smt.Symbolic.domain_axioms sym s) @ List.map (lower s) kept);
    let broken =
      List.concat_map
        (fun (b : Ts.branch) ->
          let after = List.map (lower b.post) kept in
          if unsat pre [ b.fires; Z3.Boolean.mk_not ctx (Z3.Boolean.mk_and ctx after) ] then []
          else
            List.filter_map
              (fun (c, z) ->
                if unsat pre [ b.fires; Z3.Boolean.mk_not ctx z ] then None else Some c)
              (List.combine kept after))
        branches
    in
    match broken with [] -> kept | _ -> fix (List.filter (fun c -> not (List.memq c broken)) kept)
  in
  fix initially

(* Each goal on one spec: inductive with the lemmas that are, else by
   bounded model checking and Spacer *)
let settle_on ~depth ~timeout_ms ~budget_ms spec goals lemmas =
  let ts = Ts.create (Smt.Symbolic.create spec) in
  let sym = Ts.symbolic ts in
  let ctx = Smt.Symbolic.context sym in
  let goals = List.mapi (fun i (p, h) -> (i, p, Ears.Elaborate.expr spec h)) goals in
  let kept =
    inductive ts (List.map (fun (_, _, h) -> h) goals @ List.map (Ears.Elaborate.expr spec) lemmas)
  in
  let proved, open_ = List.partition (fun (_, _, h) -> List.memq h kept) goals in
  let known =
    [ Smt.Chc.of_lemmas ts (fun st -> List.map (fun e -> Smt.Symbolic.lower sym st [] e) kept) ]
  in
  let bad h =
    Smt.Chc.Bad_state (fun st -> Z3.Boolean.mk_not ctx (Smt.Symbolic.lower sym st [] h))
  in
  let settled =
    Smt.Safety.settle ts ~depth ~timeout_ms ~budget:(Smt.Safety.budget budget_ms) ~known
      ~read:(fun _ _ _ -> ())
      (List.map (fun (i, _, h) -> (i, bad h)) open_)
  in
  List.map
    (fun (i, p, _) ->
      if List.exists (fun (i', _, _) -> i' = i) proved then (p, Proved Inductive)
      else
        match List.assoc_opt i settled with
        | Some (Smt.Safety.Proved { by; _ }) -> (p, Proved by)
        | Some (Smt.Safety.Violated { path; _ }) -> (p, Violated path)
        | Some (Smt.Safety.Bounded reason) -> (p, Bounded reason)
        | None -> (p, Bounded "not settled"))
    goals

(* What lint settles: a property of the generic product, or an invariant
   of several members (two, or a cap's), settled on every layout of their
   parents *)
type subject = One of G.property | Many of Check.invariant

let population_of = function
  | G.Invariant i -> i.pop
  | G.Parent_link { child; _ } -> child
  | G.Broadcast_handled { comp; _ } | G.Creation_accepted { comp; _ } -> comp

(* One verdict for every layout: violated on one, proved on all, else
   open *)
let combine verdicts =
  match
    List.find_opt
      (fun (_, v) -> match v with Violated _ -> true | Proved _ | Bounded _ -> false)
      verdicts
  with
  | Some found -> found
  | None -> (
      match
        List.find_opt
          (fun (_, v) -> match v with Bounded _ -> true | Proved _ | Violated _ -> false)
          verdicts
      with
      | Some found -> found
      | None -> (
          match
            List.find_opt
              (fun (_, v) ->
                match v with Proved Inductive -> false | Proved _ | Violated _ | Bounded _ -> true)
              verdicts
          with
          | Some found -> found
          | None -> List.hd verdicts))

(* The invariants settled on the same products: those of two members of
   one population, and the caps of as many members of one *)
type family = Pairs of string | Caps of { pop : string; members : int; per_parent : bool }

let family (i : Check.invariant) =
  match i.shape with
  | One | Aggregate _ -> None
  | Two -> Some (Pairs i.pop)
  | Cap { bound; per_parent } -> Some (Caps { pop = i.pop; members = bound + 1; per_parent })

(* Each layout of a family: its product, its spec, and an invariant's goal
   there *)
let layouts ~anonymous (checked : Check.checked) = function
  | Pairs pop ->
      List.map
        (fun l ->
          let t = Pair.make ~anonymous checked l in
          (t.product, t.spec, Pair.goal t))
        (Pair.layouts checked.product pop)
  | Caps { pop; members; per_parent } ->
      List.map
        (fun l ->
          let t = Cap.make ~anonymous checked l in
          (t.product, t.spec, Cap.goal t))
        (Cap.layouts checked.product ~pop ~members ~per_parent)

let settle_many ?(anonymous = Anonymous.none) ~settle_on (checked : Check.checked) one =
  let lemmas product =
    G.lemmas product
    @ List.concat_map
        (fun (p, _) ->
          if G.is_guarantee p then
            Instances.instantiate product ~pop:(population_of p) (G.holds checked.product p)
          else [])
        one
  in
  let many =
    List.filter_map (fun i -> Option.map (fun f -> (f, i)) (family i)) checked.invariants
  in
  let by_layout =
    List.concat_map
      (fun f ->
        let invariants = List.filter_map (fun (f', i) -> if f' = f then Some i else None) many in
        List.map
          (fun (product, spec, goal) ->
            settle_on spec (List.map (fun i -> (i, goal i)) invariants) (lemmas product)
            |> List.map (fun (i, v) -> (i, (product, v))))
          (layouts ~anonymous checked f))
      (List.sort_uniq compare (List.map fst many))
  in
  List.map
    (fun (_, i) ->
      let product, v =
        combine
          (List.concat_map
             (List.filter_map (fun (i', pv) -> if i' == i then Some pv else None))
             by_layout)
      in
      (Many i, product, v))
    many

(* --- With anonymous members --- *)

(* What the generic product settles when it has anonymous members: its
   properties, and the facts of the members' specs assumed of them *)
type goal = Property of G.property | Fact of Anonymous.fact

(* The facts assumed of anonymous members are those proved of the tracked
   one under the same assumption: start from every candidate, drop those
   not proved, until what is assumed is proved *)
let settle_anonymous ~settle_on (checked : Check.checked) (plan : Anonymous.t) =
  let properties = G.properties checked in
  let rec round (facts : Anonymous.fact list) =
    let anonymous = { plan with facts } in
    let product, spec = Anonymous.build anonymous checked checked.product in
    let property_ids = List.map G.property_id properties in
    let own = List.filter (fun (f : Anonymous.fact) -> not (List.mem f.id property_ids)) facts in
    let goals =
      List.map (fun p -> (Property p, G.holds checked.product p)) properties
      @ List.map (fun (f : Anonymous.fact) -> (Fact f, f.holds)) own
    in
    let verdicts = settle_on spec goals (G.lemmas product) in
    let proved id =
      List.exists
        (fun (g, v) ->
          (match v with Proved _ -> true | Violated _ | Bounded _ -> false)
          && match g with Property p -> G.property_id p = id | Fact f -> f.id = id)
        verdicts
    in
    let kept = List.filter (fun (f : Anonymous.fact) -> proved f.id) facts in
    if List.length kept = List.length facts then
      ( anonymous,
        product,
        List.filter_map
          (fun (g, v) -> match g with Property p -> Some (p, v) | Fact _ -> None)
          verdicts )
    else round kept
  in
  round (Anonymous.candidates checked plan)

(* --- Confirming a violation (step 7e) --- *)

let max_members = 3

(* The population a property's real members are added to *)
let focus = function
  | One (G.Invariant { shape = Aggregate (a :: _); _ }) -> a.counted
  | One p -> population_of p
  | Many i -> i.pop

(* The property on a product of real members only: of every instance *)
let concrete_goal (checked : Check.checked) product = function
  | G.Invariant { shape = Aggregate _; _ } as p -> G.holds checked.product p
  | (G.Invariant _ | G.Parent_link _ | G.Broadcast_handled _) as p ->
      G.conj (Instances.instantiate product ~pop:(population_of p) (G.holds checked.product p))
  | G.Creation_accepted _ as p -> G.holds checked.product p

(* The products of real members a candidate is searched on: up to three
   members of the population, on every layout of their parents, for a
   property of one member; the property's own layouts, for one of several *)
let concrete (checked : Check.checked) (anonymous : Anonymous.t) subject =
  let accumulators = { Anonymous.none with accumulators = anonymous.accumulators } in
  match subject with
  | One p ->
      List.concat_map
        (fun members ->
          List.map
            (fun l ->
              let t = Cap.make ~anonymous:accumulators checked l in
              (t.product, t.spec, concrete_goal checked t.product p))
            (Cap.layouts checked.product ~pop:(focus subject) ~members ~per_parent:false))
        (List.init max_members (fun n -> n + 1))
  | Many i -> (
      match family i with
      | Some f ->
          List.map
            (fun (product, spec, goal) -> (product, spec, goal i))
            (layouts ~anonymous:Anonymous.none checked f)
      | None -> [])

(* A violation whose path gives an anonymous member a state is a
   candidate: it stands only if a product of real members breaks the
   property too, else the property is open *)
let confirm ~settle_on (checked : Check.checked) anonymous (subject, product, v) =
  match v with
  | Violated path when Anonymous.uses_anonymous path -> (
      let rec search = function
        | [] -> None
        | (product, spec, goal) :: rest -> (
            match settle_on spec [ ((), goal) ] (G.lemmas product) with
            | [ ((), Violated path) ] -> Some (product, path)
            | [ ((), (Proved _ | Bounded _)) ] | [] | _ :: _ :: _ -> search rest)
      in
      match search (concrete checked anonymous subject) with
      | Some (product, path) -> (subject, product, Violated path)
      | None ->
          ( subject,
            product,
            Bounded
              (Printf.sprintf
                 "with the members it does not track in any state their proved invariants allow, a \
                  path breaks it, but none with up to %d real members of %s does"
                 max_members (focus subject)) ))
  | Proved _ | Violated _ | Bounded _ -> (subject, product, v)

let settle ~depth ~timeout_ms ~budget_ms (checked : Check.checked) =
  (* One budget for every product *)
  let started = Unix.gettimeofday () in
  let settle_on spec goals lemmas =
    let spent = int_of_float ((Unix.gettimeofday () -. started) *. 1000.) in
    settle_on ~depth ~timeout_ms ~budget_ms:(max 1 (budget_ms - spent)) spec goals lemmas
  in
  let plan = Anonymous.plan checked in
  if Anonymous.is_none plan then
    let one =
      settle_on (G.spec checked)
        (List.map (fun p -> (p, G.holds checked.product p)) (G.properties checked))
        (G.lemmas checked.product)
    in
    List.map (fun (p, v) -> (One p, checked.product, v)) one @ settle_many ~settle_on checked one
  else
    let anonymous, product, one = settle_anonymous ~settle_on checked plan in
    List.map (fun (p, v) -> (One p, product, v)) one @ settle_many ~anonymous ~settle_on checked one
    |> List.map (confirm ~settle_on checked anonymous)

(* --- Findings --- *)

let subject_id = function One p -> G.property_id p | Many i -> i.inv.inv_id
let subject_population = function One p -> population_of p | Many i -> i.pop

(* The populations "for any number of" is about: an aggregate's too *)
let subject_populations = function
  | One (G.Invariant { pop; shape = Aggregate accs; _ }) ->
      List.sort_uniq compare (pop :: List.map (fun (a : Check.accumulator) -> a.counted) accs)
      |> List.sort (fun a b -> compare (a <> pop) (b <> pop))
  | (One _ | Many _) as s -> [ subject_population s ]

let is_guarantee = function One p -> G.is_guarantee p | Many _ -> true

let line_of (checked : Check.checked) = function
  | One (G.Invariant i) | Many i -> Some i.inv.inv_line
  | One (G.Parent_link { child; _ }) ->
      Option.map (fun (c : P.component) -> c.decl.comp_line) (P.find checked.product child)
  | One (G.Broadcast_handled { rule; _ } | G.Creation_accepted { rule; _ }) -> Some rule.line

let describe_members counts =
  String.concat " and "
    (List.map
       (fun (p, n) -> Printf.sprintf "%d member%s of %s" n (if n = 1 then "" else "s") p)
       counts)

let violated product subject path =
  let kind, what =
    match subject with
    | One (G.Invariant i) ->
        ( Finding.SystemInvariantViolation,
          match (i.shape, i.inv.head) with
          | Aggregate _, Whole ->
              Printf.sprintf "the system breaks %s" (S.string_of_expr i.inv.predicate)
          | Aggregate _, Members _ ->
              Printf.sprintf "a member of %s and its children break %s" i.pop
                (S.string_of_expr i.inv.predicate)
          | (One | Two | Cap _), (Whole | Members _) ->
              Printf.sprintf "a member of %s breaks %s" i.pop (S.string_of_expr i.inv.predicate) )
    | Many i ->
        ( Finding.SystemInvariantViolation,
          match i.shape with
          | Cap { bound; _ } ->
              Printf.sprintf "%d members of %s satisfy the condition together, breaking %s"
                (bound + 1) i.pop
                (S.string_of_expr i.inv.predicate)
          | One | Two | Aggregate _ ->
              Printf.sprintf "two members of %s break %s" i.pop (S.string_of_expr i.inv.predicate)
        )
    | One (G.Parent_link { child; parent; via }) ->
        ( Finding.SystemInvariantViolation,
          Printf.sprintf
            "a member of %s ends up with %s naming another %s than the one it was created on" child
            via parent )
    | One (G.Broadcast_handled { rule; comp; event; state }) ->
        ( Finding.BroadcastUnhandled,
          Printf.sprintf
            "%s steps every member of %s with %s, but a member can reach %s, where it has no rule \
             for %s, so the whole step is refused while it stays there"
            rule.id comp event state event )
    | One (G.Creation_accepted { rule; comp }) ->
        ( Finding.CreateNotInitial,
          Printf.sprintf
            "%s creates a member of %s with values its spec's initial state refuses, so the whole \
             step is rejected"
            rule.id comp )
  in
  (kind, Printf.sprintf "%s (a path with %s)" what (describe_members (Witness.members product path)))

let unsettled ~depth subject reason =
  match subject with
  | One (G.Invariant _ | G.Parent_link _) ->
      ( Finding.SystemInvariantViolation,
        Printf.sprintf
          "%s is %s on the generic product, whatever the number of members of %s, but not proved: \
           %s"
          (subject_id subject) (Smt.Safety.bound depth) (subject_population subject) reason )
  | Many i ->
      ( Finding.SystemInvariantViolation,
        Printf.sprintf
          "%s is %s on the products with %d members of %s, whatever the number of members, but not \
           proved: %s"
          i.inv.inv_id (Smt.Safety.bound depth)
          (match i.shape with Cap { bound; _ } -> bound + 1 | One | Two | Aggregate _ -> 2)
          i.pop reason )
  | One (G.Broadcast_handled { rule; comp; event; state }) ->
      ( Finding.BroadcastUnhandled,
        Printf.sprintf
          "%s steps every member of %s with %s, which a member in %s has no rule for; no path \
           reaches %s within %d steps, but it is not proved unreachable: %s"
          rule.id comp event state state depth reason )
  | One (G.Creation_accepted { rule; comp }) ->
      ( Finding.CreateNotInitial,
        Printf.sprintf
          "no path within %d steps makes %s create a member of %s its initial state refuses, but \
           it is not proved: %s"
          depth rule.id comp reason )

let finding_of ~depth (checked : Check.checked) (subject, product, v) =
  let ids = [ subject_id subject ] and line = line_of checked subject in
  match v with
  | Proved _ -> None
  | Violated path ->
      let kind, message = violated product subject path in
      Some (Finding.make ?line ~counterexample:(Witness.render product path) Error kind ids message)
  | Bounded reason ->
      let kind, message = unsettled ~depth subject reason in
      Some (Finding.make ?line Note kind ids message)

let lint ?(depth = Smt.Bmc.default_depth) ?(timeout_ms = Smt.Chc.default_timeout_ms)
    ?(budget_ms = Smt.Chc.default_budget_ms) (checked : Check.checked) =
  let verdicts = settle ~depth ~timeout_ms ~budget_ms checked in
  let findings = List.filter_map (finding_of ~depth checked) verdicts in
  let guarantees = List.filter (fun (s, _, _) -> is_guarantee s) verdicts in
  let evidence =
    List.map
      (fun (s, _, v) ->
        {
          Finding.subject = Rule (subject_id s);
          level =
            (match v with
            | Proved how -> Finding.Proved how
            | Violated _ -> Finding.Violated
            | Bounded _ -> Finding.Bounded depth);
        })
      guarantees
  in
  let populations = List.map (fun (s, _, _) -> (subject_id s, subject_populations s)) guarantees in
  { findings; evidence; populations }
