open Ears.Ast
open Smt
module Ts = Transition_system
module F = Ears.Finding
open Diff_types
open Diff_query
open Diff_rules

let safety_ids (spec : spec) =
  List.filter_map (fun (r : rule) -> if is_safety_rule r then Some r.id else None) spec.rules

(* (rule ID, state, command) for every forbidden emission *)
let forbidden (spec : spec) =
  List.concat_map
    (fun (r : rule) ->
      match r.kind with
      | StateForbidEmit { state; commands; _ } -> List.map (fun c -> (r.id, state, c)) commands
      | Ubiquitous _ | StateDriven _ | Temporal _ | EventDriven _ -> [])
    spec.rules

let predicate_of (r : rule) =
  match r.kind with
  | Ubiquitous { predicate; _ } | StateDriven { predicate; _ } -> [ predicate ]
  | StateForbidEmit _ | Temporal _ | EventDriven _ -> []

(* [a <= b] (or [b >= a]) as (a, b) *)
let as_le z =
  match Z3.Expr.get_args z with
  | [ a; b ] when Z3.Arithmetic.is_le z -> Some (a, b)
  | [ a; b ] when Z3.Arithmetic.is_ge z -> Some (b, a)
  | _ -> None

(* [a <= b] and [b <= a] read better as [a == b] *)
let merge_equalities env literals =
  let rec go = function
    | [] -> []
    | l :: rest -> (
        let mirror (a, b) l' =
          match as_le l' with
          | Some (b', a') -> Z3.Expr.equal a a' && Z3.Expr.equal b b'
          | None -> false
        in
        match as_le l with
        | Some ((a, b) as le) -> (
            match List.partition (mirror le) rest with
            | _ :: _, rest -> Z3.Boolean.mk_eq env.ctx a b :: go rest
            | [], _ -> l :: go rest)
        | None -> l :: go rest)
  in
  go literals

(* What the states [given] admits and [excluded] does not have in common,
   in spec syntax when it is short enough to read: the difference
   simplified into literals, keeping only those needed to exclude every
   [excluded] state among the [given] ones (so [fee <= amount] next to
   [fee < amount] becomes [fee == amount]) *)
let describe env ~given ~excluded =
  let goal = Z3.Goal.mk_goal env.ctx false false false in
  Z3.Goal.add goal [ given; neg env excluded ];
  (* One goal through each tactic in turn; a split into cases has no
     one-line description *)
  let apply goals name =
    List.concat_map
      (fun g ->
        Z3.Tactic.ApplyResult.get_subgoals
          (Z3.Tactic.apply (Z3.Tactic.mk_tactic env.ctx name) g None))
      goals
  in
  let needed literals =
    List.fold_left
      (fun kept l ->
        let without = List.filter (fun l' -> not (Z3.Expr.equal l l')) kept in
        if holds env ~what:"a description" (without @ [ given; excluded ]) then kept else without)
      literals literals
  in
  let rec flatten f =
    let f = Z3.Expr.simplify f None in
    if Z3.Boolean.is_and f then List.concat_map flatten (Z3.Expr.get_args f) else [ f ]
  in
  match List.fold_left apply [ goal ] [ "simplify"; "propagate-ineqs"; "simplify" ] with
  | [ sub ] -> (
      let literals =
        needed (merge_equalities env (List.concat_map flatten (Z3.Goal.get_formulas sub)))
      in
      let simplified = match literals with [ l ] -> l | ls -> conj env ls in
      let raised =
        List.find_map
          (fun (sym, s) -> Symbolic.to_expr sym s simplified)
          [ (env.n_sym, env.n_s); (env.o_sym, env.o_s) ]
      in
      match raised with
      | Some e when String.length (string_of_expr e) <= 80 -> Some (string_of_expr e)
      | Some _ | None -> None)
  | _ | (exception Z3.Error _) -> None

(* Invariants: an old one is weakened when the new spec's invariants admit
   a state it forbade; a new one strengthens when the old invariants
   admitted a state it forbids *)
let invariant_changes env =
  let o_spec = o_spec env and n_spec = n_spec env in
  let domain =
    Symbolic.domain_axioms env.o_sym env.o_s @ Symbolic.domain_axioms env.n_sym env.n_s
  in
  let o_invs = Symbolic.invariants env.o_sym env.o_s
  and n_invs = Symbolic.invariants env.n_sym env.n_s in
  (* A state-driven rule's witness shows the status too *)
  let names id =
    let rules = List.filter_map (fun spec -> find_rule spec id) [ o_spec; n_spec ] in
    let in_state =
      List.exists
        (fun (r : rule) ->
          match r.kind with
          | StateDriven _ -> true
          | Ubiquitous _ | StateForbidEmit _ | Temporal _ | EventDriven _ -> false)
        rules
    in
    fields_read env ~status:in_state (List.concat_map predicate_of rules)
  in
  (* The rule is [Some z] in [spec]'s invariants; else the spec states
     nothing under its ID *)
  let changes ~what ~from_invs ~to_invs make =
    List.filter_map
      (fun (id, z) ->
        let witness =
          witness_of env ~what:(what id) ~names:(names id)
            (domain @ List.map snd to_invs @ [ neg env z ])
        in
        Option.map
          (fun witness ->
            let given = match List.assoc_opt id to_invs with Some z' -> z' | None -> truth env in
            (id, make (describe env ~given ~excluded:z) witness))
          witness)
      from_invs
  in
  changes
    ~what:(fun id -> "whether the new spec still forbids what " ^ id ^ " forbade")
    ~from_invs:o_invs ~to_invs:n_invs
    (fun allowed witness -> Weakened { allowed; witness })
  @ changes
      ~what:(fun id -> "whether the old spec already forbade what " ^ id ^ " forbids")
      ~from_invs:n_invs ~to_invs:o_invs
      (fun forbidden witness -> Strengthened { forbidden; witness })

(* A state and step where the spec emits the command in the state, if any:
   its pre-state valid in that spec *)
let emission_witness env ~side ~state ~command =
  let ts, sym, s, e, spec =
    match side with
    | Old -> (env.o_ts, env.o_sym, env.o_s, env.o_e, o_spec env)
    | New -> (env.n_ts, env.n_sym, env.n_s, env.n_e, n_spec env)
  in
  let valid =
    Symbolic.domain_axioms sym s
    @ List.map snd (Symbolic.invariants sym s)
    @ [ Ts.well_formed ts e; Symbolic.in_state sym s state ]
  in
  List.find_map
    (fun event ->
      let emits =
        List.filter_map
          (fun (em : Ts.emission) ->
            if
              em.command = command
              && List.mem em.rule_id
                   (List.filter_map
                      (fun r -> if r.event = event then Some r.id else None)
                      (event_rules spec))
            then Some em.emitted
            else None)
          (Ts.emissions ts s e)
      in
      if emits = [] then None
      else
        let guards =
          List.filter_map (fun r -> if r.event = event then r.guard else None) (event_rules spec)
        in
        Option.map
          (fun w -> w @ [ ("event", F.String event) ])
          (witness_of env
             ~what:(Printf.sprintf "whether %s can be emitted in %s" command state)
             ~names:(fields_read env ~event ~status:true guards)
             ~event
             (valid @ [ Ts.event_is ts e event; disj env emits ])))
    (Ts.events ts)

(* Forbidden emissions: an old rule is weakened when no new rule forbids
   one of its (state, command) pairs, a new rule strengthens when no old
   rule forbade one of its *)
let forbid_changes env =
  let o_forbidden = forbidden (o_spec env) and n_forbidden = forbidden (n_spec env) in
  let pair (_, s, c) = (s, c) in
  let uncovered rules others =
    List.filter (fun f -> not (List.mem (pair f) (List.map pair others))) rules
  in
  let first_per_rule fs =
    List.fold_left
      (fun acc ((id, _, _) as f) -> if List.mem_assoc id acc then acc else acc @ [ (id, f) ])
      [] fs
  in
  let text (_, s, c) = Printf.sprintf "emit %s in %s" c s in
  List.map
    (fun (id, ((_, state, command) as f)) ->
      let witness = Option.value (emission_witness env ~side:New ~state ~command) ~default:[] in
      (id, Weakened { allowed = Some (text f); witness }))
    (first_per_rule (uncovered o_forbidden n_forbidden))
  @ List.map
      (fun (id, ((_, state, command) as f)) ->
        let witness = Option.value (emission_witness env ~side:Old ~state ~command) ~default:[] in
        (id, Strengthened { forbidden = Some (text f); witness }))
      (first_per_rule (uncovered n_forbidden o_forbidden))

(* Temporal rules, by ID, compared by pattern and operands: each list of
   occurrences is a set, and a pattern forbids more with more occurrences
   in some of its lists (more triggers, more forbidden steps) and fewer in
   others (fewer that end the scope, fewer that satisfy a precedence). The
   comparison is sound for the lock: whatever it cannot show to forbid at
   least as much is a weakening, even when the spec could never do what
   the change allows. Another pattern, or a removed rule, is one. *)
let temporal_changes env =
  let o_rules = temporal_rules env.o_orig and n_rules = temporal_rules env.n_orig in
  let minus a b = List.filter (fun o -> not (List.mem o b)) a in
  let verb os = string_of_occurrences ~verb:true os in
  (* What [b] allows that [a] forbade, one phrase per kind of difference *)
  let loosened a b =
    match (a, b) with
    | Absence a, Absence b ->
        List.filter_map Fun.id
          [
            (match minus a.never b.never with
            | [] -> None
            | qs -> Some (Printf.sprintf "%s after %s" (verb qs) (doing a.after)));
            (match minus a.after b.after with
            | [] -> None
            | ps -> Some (Printf.sprintf "%s after %s" (verb a.never) (doing ps)));
            (match minus b.until a.until with
            | [] -> None
            | rs ->
                Some
                  (Printf.sprintf "%s after %s and then %s" (verb a.never) (doing a.after)
                     (doing rs)));
          ]
    | Precedence a, Precedence b ->
        List.filter_map Fun.id
          [
            (match minus a.occurs b.occurs with
            | [] -> None
            | qs -> Some (Printf.sprintf "%s without %s first" (verb qs) (doing a.only_after)));
            (match minus b.only_after a.only_after with
            | [] -> None
            | ps -> Some (Printf.sprintf "%s after only %s" (verb a.occurs) (doing ps)));
          ]
    | Absence _, Precedence _ | Precedence _, Absence _ -> []
  in
  let text parts = Some (String.concat "; " parts) in
  let name = function Absence _ -> "an absence" | Precedence _ -> "a precedence" in
  List.concat_map
    (fun (id, o) ->
      match List.assoc_opt id n_rules with
      | None -> [ (id, Weakened { allowed = None; witness = [] }) ]
      | Some n when name n <> name o ->
          let changed =
            Printf.sprintf "what %s pattern decides (it was %s pattern)" (name n) (name o)
          in
          [
            (id, Weakened { allowed = Some changed; witness = [] });
            (id, Strengthened { forbidden = Some changed; witness = [] });
          ]
      | Some n -> (
          (match loosened o n with
            | [] -> []
            | parts -> [ (id, Weakened { allowed = text parts; witness = [] }) ])
          @
          match loosened n o with
          | [] -> []
          | parts -> [ (id, Strengthened { forbidden = text parts; witness = [] }) ]))
    o_rules
  @ List.filter_map
      (fun (id, _) ->
        if List.mem_assoc id o_rules then None
        else Some (id, Strengthened { forbidden = None; witness = [] }))
      n_rules

let safety env =
  let changes = invariant_changes env @ forbid_changes env @ temporal_changes env in
  let o_ids = safety_ids env.o_orig and n_ids = safety_ids env.n_orig in
  let ids = o_ids @ List.filter (fun id -> not (List.mem id o_ids)) n_ids in
  List.concat_map
    (fun id ->
      let before =
        Option.bind (find_rule env.o_orig id) (fun r -> if List.mem id o_ids then Some r else None)
      and after =
        Option.bind (find_rule env.n_orig id) (fun r -> if List.mem id n_ids then Some r else None)
      in
      let entry verdict = { id; before; after; verdict } in
      match List.filter_map (fun (id', v) -> if id' = id then Some (entry v) else None) changes with
      | [] ->
          let rewritten =
            match (before, after) with
            | Some b, Some a -> b.kind <> a.kind
            | Some _, None | None, Some _ -> true
            | None, None -> false
          in
          if rewritten then [ entry Restated ] else []
      | entries -> entries)
    ids
