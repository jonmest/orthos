open Ears
open Ast
module P = Product
module I = Instances
module G = Generic

type fact = { pop : string; id : string; holds : expr }
type t = { pops : string list; facts : fact list; accumulators : Check.accumulator list }

let none = { pops = []; facts = []; accumulators = [] }
let is_none t = t.pops = [] && t.accumulators = []

(* --- Which populations have anonymous siblings --- *)

(* The populations a rule steps or creates a member of together with
   shared state: a singleton or one of the member's ancestors *)
let sharing (product : P.t) (r : Check.rule) =
  let stepped =
    List.filter_map
      (function
        | Check.Stepped { comp; _ } -> Some comp | Check.Created _ | Check.Stepped_every _ -> None)
      r.targets
  in
  List.filter_map
    (function
      | Check.Created { comp; _ } | Check.Stepped { comp; _ } ->
          let c = P.component product comp in
          let ancestors = List.tl (P.lineage product comp) in
          let shared s =
            s <> comp && (List.mem s ancestors || not (P.is_population (P.component product s)))
          in
          if P.is_population c && List.exists shared stepped then Some comp else None
      | Check.Stepped_every _ -> None)
    r.targets

(* Each accumulator once: invariants about the same aggregate share it *)
let accumulators (checked : Check.checked) =
  List.fold_left
    (fun seen (a : Check.accumulator) ->
      if List.exists (fun (b : Check.accumulator) -> b.acc = a.acc) seen then seen else seen @ [ a ])
    []
    (List.concat_map
       (fun (i : Check.invariant) ->
         match i.shape with Aggregate accs -> accs | One | Two | Cap _ -> [])
       checked.invariants)

let plan (checked : Check.checked) =
  {
    pops =
      List.sort_uniq compare
        (List.concat_map (sharing checked.product) checked.rules
        @ List.map (fun (a : Check.accumulator) -> a.counted) (accumulators checked));
    facts = [];
    accumulators = accumulators checked;
  }

(* An anonymous member's ancestors are anonymous too, on the chains that
   leave the tracked ones above the member *)
let anonymous_populations (product : P.t) pops =
  List.sort_uniq compare (List.concat_map (P.lineage product) pops)

(* --- Facts an anonymous member satisfies --- *)

let spec_invariants (product : P.t) pop =
  let c = P.component product pop in
  let exists e = G.implies (Var (P.present pop)) e in
  List.filter_map
    (fun (r : rule) ->
      let fact holds = Some { pop; id = pop ^ ":" ^ r.id; holds = exists holds } in
      match r.kind with
      | Ubiquitous { predicate; _ } -> fact (P.rename c ~env:[] predicate)
      | StateDriven { state; predicate; _ } ->
          fact (G.implies (P.in_state c state) (P.rename c ~env:[] predicate))
      | StateForbidEmit _ | Temporal _ | EventDriven _ -> None)
    c.spec.rules

let candidates (checked : Check.checked) t =
  let pops = anonymous_populations checked.product t.pops in
  List.filter_map
    (fun (p : G.property) ->
      let fact pop = Some { pop; id = G.property_id p; holds = G.holds checked.product p } in
      match p with
      | Invariant ({ shape = One; _ } as i) when List.mem i.pop pops -> fact i.pop
      | Parent_link { child; _ } when List.mem child pops -> fact child
      | Invariant _ | Parent_link _ | Broadcast_handled _ | Creation_accepted _ -> None)
    (G.properties checked)
  @ List.concat_map (spec_invariants checked.product) pops

(* --- The anonymous instances --- *)

let first_anonymous = 11

let is_anonymous name =
  match String.rindex_opt name '\'' with
  | Some i -> (
      match int_of_string_opt (String.sub name (i + 1) (String.length name - i - 1)) with
      | Some n -> n >= first_anonymous
      | None -> false)
  | None -> false

(* For each population, one chain of anonymous instances per level its
   chain can leave the tracked ones at: the member alone under a tracked
   parent, the member and its parent under a tracked grandparent, and so on *)
let anonymize (product : P.t) pops =
  let next = Hashtbl.create 8 in
  let fresh pop =
    let n = Option.value (Hashtbl.find_opt next pop) ~default:first_anonymous in
    Hashtbl.replace next pop (n + 1);
    n
  in
  let chains pop =
    let lineage = Array.of_list (P.lineage product pop) in
    let top = Array.length lineage - 1 in
    List.concat_map
      (fun level ->
        let attach =
          if level = top then [ None ]
          else List.map Option.some (I.instances product lineage.(level + 1))
        in
        List.concat_map
          (fun parent ->
            let rec down level parent acc =
              if level < 0 then List.rev acc
              else
                let index = fresh lineage.(level) in
                down (level - 1)
                  (Some (P.instance_name lineage.(level) index))
                  ({ P.of_pop = lineage.(level); index; parent } :: acc)
            in
            down level parent [])
          attach)
      (List.init (top + 1) Fun.id)
  in
  let extras = List.concat_map chains pops in
  ( P.with_instances product extras,
    List.map (fun (x : P.extra) -> P.instance_name x.of_pop x.index) extras )

(* --- Any state the facts allow --- *)

let havoc_event a = a ^ "#havoc"
let fresh_name f = "#new " ^ f

let substitute (env : (string * expr) list) =
  map_expr (function
    | Var v as e -> Option.value (List.assoc_opt v env) ~default:e
    | ( IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
      | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
        e)

(* An anonymous member takes any state its population's facts allow, or
   none, between its steps: a member the proof does not track *)
let havoc (product : P.t) facts a =
  let c = P.component product a in
  let fields = P.fields c in
  let env = List.map (fun (f, _) -> (f, Var (fresh_name f))) fields in
  let fresh e = substitute env e in
  let present = Var (fresh_name (P.present a)) in
  let chain = I.chain product a in
  let facts =
    List.filter_map
      (fun f -> if f.pop = P.origin c then Some (fresh (I.rename ~per:[] chain f.holds)) else None)
      facts
  in
  let initial =
    fresh
      (G.conj
         (P.in_state c c.spec.initial.init_state
         :: List.map (fun (_, e) -> P.rename c ~env:[] e) (initial_conditions c.spec)))
  in
  let parent =
    match P.parent product c with
    | Some (p, _) -> [ G.implies present (Var (P.present (P.name p))) ]
    | None -> []
  in
  let keys =
    List.filter_map
      (fun inst ->
        if is_anonymous inst then None
        else Some (Not (BinOp (Eq, Var (fresh_name (P.key a)), Var (P.key inst)))))
      (I.instances product (P.origin c))
  in
  let children =
    List.filter_map
      (fun (d : P.component) ->
        match P.parent product d with
        | Some (p, _) when P.name p = a -> Some (Not (Var (P.present (P.name d))))
        | Some _ | None -> None)
      product.components
  in
  let rule =
    {
      id = a ^ " (any state)";
      line = c.decl.comp_line;
      critical = false;
      kind =
        EventDriven
          {
            event = havoc_event a;
            params = [];
            guard =
              Some
                (G.conj
                   ((G.implies present (G.conj facts) :: G.implies (Not present) initial :: parent)
                   @ keys @ children));
            otherwise = false;
            outcome = G.transition env;
          };
    }
  in
  let signature =
    {
      sig_name = havoc_event a;
      sig_params = List.map (fun (f, ty) -> (fresh_name f, ty)) fields;
      sig_line = 0;
    }
  in
  (rule, signature)

(* --- Accumulators --- *)

(* The instances an accumulator sums over: every member, or the children
   of the tracked parent *)
let contributors (product : P.t) (acc : Check.accumulator) =
  let counted = P.component product acc.counted in
  let head = Option.map (fun (p, _) -> P.name p) (P.parent product counted) in
  List.filter
    (fun inst ->
      (not acc.per_parent)
      || Option.map (fun (p, _) -> P.name p) (P.parent product (P.component product inst)) = head)
    (I.instances product acc.counted)

let contribution (product : P.t) (acc : Check.accumulator) inst =
  let at = I.rename ~per:[] (I.chain product inst) in
  Call (conditional, [ BinOp (And, Var (P.present inst), at acc.condition); at acc.value; IntLit 0 ])

(* A step changes an accumulator by the change of each member it steps *)
let accumulate (product : P.t) accumulators (r : rule) =
  match r.kind with
  | EventDriven ({ outcome = Transition ({ updates; _ } as tr); _ } as k) ->
      let more =
        List.filter_map
          (fun (acc : Check.accumulator) ->
            let deltas =
              List.filter_map
                (fun inst ->
                  let before = contribution product acc inst in
                  let after = substitute updates before in
                  if after = before then None else Some (BinOp (Sub, after, before)))
                (contributors product acc)
            in
            match deltas with
            | [] -> None
            | _ :: _ ->
                Some (acc.acc, List.fold_left (fun e d -> BinOp (Add, e, d)) (Var acc.acc) deltas))
          accumulators
      in
      {
        r with
        kind = EventDriven { k with outcome = Transition { tr with updates = updates @ more } };
      }
  | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> r

(* --- The product --- *)

let build t (checked : Check.checked) (product : P.t) =
  let product, anonymous = anonymize product t.pops in
  let spec = G.spec_of product (I.groups product checked.rules) in
  let havocs = List.map (havoc product t.facts) anonymous in
  let rules = List.map (accumulate product t.accumulators) spec.rules in
  let accs =
    List.sort_uniq compare (List.map (fun (a : Check.accumulator) -> a.acc) t.accumulators)
  in
  let init_where =
    G.conj
      (Option.to_list spec.initial.init_where
      @ List.map (fun acc -> BinOp (Eq, Var acc, IntLit 0)) accs)
  in
  ( product,
    {
      spec with
      fields = spec.fields @ List.map (fun acc -> (acc, TInt)) accs;
      events = spec.events @ List.map snd havocs;
      initial = { spec.initial with init_where = Some init_where };
      rules = rules @ List.map fst havocs;
    } )

let uses_anonymous (path : Finding.counterexample) =
  List.exists
    (fun (s : Finding.step) ->
      let n = String.length s.event in
      n > 6 && String.sub s.event (n - 6) 6 = "#havoc")
    path.steps
