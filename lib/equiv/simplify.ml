open Ears.Ast

type kind = Drop_conjunct | Group_states | Merge_rules | Merge_states

type suggestion = {
  id : string;
  kind : kind;
  rule_ids : string list;
  states : string list;
  description : string;
  before_text : string;
  after_text : string;
  basis : string list;
}

type state_distinction = { state_a : string; state_b : string; reason : string }

type report = {
  domain : string;
  suggestions : suggestion list;
  state_distinctions : state_distinction list;
  applied : string list;
}

let string_of_kind = function
  | Drop_conjunct -> "drop-conjunct"
  | Group_states -> "group-states"
  | Merge_rules -> "merge-rules"
  | Merge_states -> "merge-states"

let conjoin = function
  | [] -> None
  | x :: xs -> Some (List.fold_left (fun acc e -> BinOp (And, acc, e)) x xs)

let disjoin = function
  | [] -> BoolLit false
  | x :: xs -> List.fold_left (fun acc e -> BinOp (Or, acc, e)) x xs

let rule_touches_payload (spec : spec) (rule : rule) =
  let payload_fields = List.concat_map (fun (_, fs) -> List.map fst fs) spec.payloads in
  if payload_fields = [] then false
  else
    let expr_touches e = List.exists (fun f -> uses_var f e) payload_fields in
    match rule.kind with
    | EventDriven { guard; outcome; _ } -> (
        (match guard with Some g -> expr_touches g | None -> false)
        ||
        match outcome with
        | Transition { updates; commands; _ } ->
            List.exists (fun (f, e) -> List.mem f payload_fields || expr_touches e) updates
            || List.exists (fun (c : command_emit) -> List.exists expr_touches c.cmd_args) commands
        | Reject _ | Ignore _ -> false)
    | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> false

let format_event_rule (spec : spec) (r : rule) : string =
  match r.kind with
  | EventDriven { event; params; guard; otherwise; outcome } ->
      let ev_str =
        match params with
        | [] -> event
        | ps ->
            let ps_str =
              String.concat ", "
                (List.map
                   (fun (p, t_opt) ->
                     match t_opt with
                     | Some t -> Printf.sprintf "%s: %s" p (string_of_ty t)
                     | None -> p)
                   ps)
            in
            Printf.sprintf "%s(%s)" event ps_str
      in
      let guard_str =
        match (guard, otherwise) with
        | None, false -> ""
        | Some g, false -> Printf.sprintf "if %s, " (string_of_expr g)
        | None, true -> "otherwise, "
        | Some g, true -> Printf.sprintf "if %s, otherwise, " (string_of_expr g)
      in
      let out_str =
        match outcome with
        | Reject reason -> Printf.sprintf "reject with %S" reason
        | Ignore reason -> Printf.sprintf "ignore because %S" reason
        | Transition { target; updates; commands } ->
            let tgt_str =
              match target with Goto st -> Printf.sprintf "transition to %s" st | Stay -> "stay"
            in
            let upd_str =
              match updates with
              | [] -> ""
              | us ->
                  " and set "
                  ^ String.concat ", "
                      (List.map (fun (f, e) -> Printf.sprintf "%s = %s" f (string_of_expr e)) us)
            in
            let cmd_str =
              match commands with
              | [] -> ""
              | cs ->
                  " and emit "
                  ^ String.concat ", "
                      (List.map
                         (fun (c : command_emit) ->
                           match c.cmd_args with
                           | [] -> c.cmd_name
                           | args ->
                               Printf.sprintf "%s(%s)" c.cmd_name
                                 (String.concat ", " (List.map string_of_expr args)))
                         cs)
            in
            tgt_str ^ upd_str ^ cmd_str
      in
      ignore spec;
      Printf.sprintf "[%s] When %s occurs, %sthe system shall %s." r.id ev_str guard_str out_str
  | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> ""

(* §4: Guard simplification (conjunct dropping), certified by Spec_equiv.check *)
let find_drop_conjuncts ~check_equiv ~locked_rules (spec : spec) =
  let counter = ref 0 in
  let results = ref [] in
  List.iter
    (fun (r : rule) ->
      if List.mem r.id locked_rules then ()
      else
        match r.kind with
        | EventDriven ({ guard = Some g; _ } as ev) ->
            let cs = conjuncts g in
            if List.length cs >= 2 then
              let touches_payload = rule_touches_payload spec r in
              List.iteri
                (fun idx c ->
                  let keep_for_payload = touches_payload && Option.is_some (pinned_state spec c) in
                  if not keep_for_payload then
                    let rest = List.filteri (fun j _ -> j <> idx) cs in
                    let new_guard = conjoin rest in
                    let new_rule = { r with kind = EventDriven { ev with guard = new_guard } } in
                    let cand_rules =
                      List.map (fun (r' : rule) -> if r'.id = r.id then new_rule else r') spec.rules
                    in
                    let cand = { spec with rules = cand_rules } in
                    let is_eq, basis = check_equiv spec cand in
                    if is_eq then (
                      incr counter;
                      let id = Printf.sprintf "S4-%02d" !counter in
                      results :=
                        {
                          id;
                          kind = Drop_conjunct;
                          rule_ids = [ r.id ];
                          states = [];
                          description =
                            Printf.sprintf "Drop redundant conjunct `%s` from %s" (string_of_expr c)
                              r.id;
                          before_text = format_event_rule spec r;
                          after_text = format_event_rule spec new_rule;
                          basis;
                        }
                        :: !results))
                cs
        | EventDriven { guard = None; _ }
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
            ())
    spec.rules;
  List.rev !results

(* Extract (pinned_state, remaining_conjuncts) from a guard *)
let split_status_guard (spec : spec) = function
  | None -> (None, [])
  | Some g ->
      let cs = conjuncts g in
      let rec find acc = function
        | [] -> (None, List.rev acc)
        | c :: rest -> (
            match pinned_state spec c with
            | Some s -> (Some s, List.rev_append acc rest)
            | None -> find (c :: acc) rest)
      in
      find [] cs

type event_rule = rule * string * (string * ty option) list * expr option * outcome

let event_rules ~locked_rules (spec : spec) : event_rule list =
  List.filter_map
    (fun (r : rule) ->
      if List.mem r.id locked_rules then None
      else
        match r.kind with
        | EventDriven { event; params; guard; outcome; _ } -> Some (r, event, params, guard, outcome)
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    spec.rules

(* Rules sharing (event, params, outcome), in Hashtbl traversal order *)
let group_event_rules (rules : event_rule list) =
  let groups = Hashtbl.create 16 in
  List.iter
    (fun ((_r, event, params, _guard, outcome) as entry) ->
      let key = (event, params, outcome) in
      let prev = Option.value (Hashtbl.find_opt groups key) ~default:[] in
      Hashtbl.replace groups key (prev @ [ entry ]))
    rules;
  Hashtbl.fold (fun _key members acc -> members :: acc) groups [] |> List.rev

(* The guard of the rule that replaces [members], and the kind of simplification it is *)
let merged_guard spec (members : event_rule list) =
  let splits = List.map (fun (_, _, _, g, _) -> split_status_guard spec g) members in
  let all_pinned = List.for_all (fun (s, _) -> Option.is_some s) splits in
  let rest_same =
    match splits with (_, r0) :: tl -> List.for_all (fun (_, r) -> r = r0) tl | [] -> false
  in
  if all_pinned && rest_same then
    let sts = List.filter_map fst splits in
    let rest = snd (List.hd splits) in
    let status_disj = disjoin (List.map (fun s -> BinOp (Eq, Var state_field, StateLit s)) sts) in
    let g =
      match conjoin rest with
      | None -> Some status_disj
      | Some r_expr -> Some (BinOp (And, status_disj, r_expr))
    in
    (Group_states, g, sts)
  else
    let guards = List.filter_map (fun (_, _, _, g, _) -> g) members in
    let g = if List.length guards < List.length members then None else Some (disjoin guards) in
    (Merge_rules, g, [])

(* The first member's rule with the merged guard, standing for all of [members] *)
let merged_rule ((first_r : rule), first_event, first_params, _, first_outcome) guard =
  {
    first_r with
    kind =
      EventDriven
        {
          event = first_event;
          params = first_params;
          guard;
          otherwise = false;
          outcome = first_outcome;
        };
  }

(* §5 Grouping shared transitions & §6 Rule merging within an event *)
let find_rule_merges ~check_equiv ~locked_rules (spec : spec) =
  let merge_candidate (results, counter5, counter6) (members : event_rule list) =
    let any_payload = List.exists (fun (r, _, _, _, _) -> rule_touches_payload spec r) members in
    if List.length members < 2 || any_payload then (results, counter5, counter6)
    else
      let (((first_r : rule), first_event, _, _, _) as first) = List.hd members in
      let ids = List.map (fun ((r : rule), _, _, _, _) -> r.id) members in
      let kind, guard, states_touched = merged_guard spec members in
      let merged = merged_rule first guard in
      let drop_ids = List.tl ids in
      let cand_rules =
        List.filter_map
          (fun (r : rule) ->
            if r.id = first_r.id then Some merged
            else if List.mem r.id drop_ids then None
            else Some r)
          spec.rules
      in
      let is_eq, basis = check_equiv spec { spec with rules = cand_rules } in
      if not is_eq then (results, counter5, counter6)
      else
        let id, counter5, counter6 =
          match kind with
          | Group_states -> (Printf.sprintf "S5-%02d" (counter5 + 1), counter5 + 1, counter6)
          | Merge_rules -> (Printf.sprintf "S6-%02d" (counter6 + 1), counter5, counter6 + 1)
          | Drop_conjunct | Merge_states -> ("S0-00", counter5, counter6)
        in
        let before_text =
          String.concat "\n" (List.map (fun (r, _, _, _, _) -> format_event_rule spec r) members)
        in
        let merge =
          {
            id;
            kind;
            rule_ids = ids;
            states = states_touched;
            description =
              Printf.sprintf "Merge %s on %s into %s" (String.concat ", " ids) first_event
                first_r.id;
            before_text;
            after_text = format_event_rule spec merged;
            basis;
          }
        in
        (merge :: results, counter5, counter6)
  in
  let results, _, _ =
    List.fold_left merge_candidate ([], 0, 0) (group_event_rules (event_rules ~locked_rules spec))
  in
  List.rev results

(* Z3 helper: check if two guard expressions are semantically equivalent
   under [spec]'s ubiquitous invariants (and whether a guard is satisfiable
   in state [st]). *)
let z3_guard_checks (spec : spec) =
  let elab = Ears.Elaborate.spec spec in
  let env = Smt.Symbolic.create elab in
  let ctx = Smt.Symbolic.context env in
  let st_sym = Smt.Symbolic.fresh_state env ~tag:"" in
  let ub_invs =
    List.filter_map
      (fun (r : rule) ->
        match r.kind with
        | Ubiquitous { predicate; _ } -> Some predicate
        | StateDriven _ | StateForbidEmit _ | Temporal _ | EventDriven _ -> None)
      elab.rules
  in
  let state_invs st =
    List.filter_map
      (fun (r : rule) ->
        match r.kind with
        | StateDriven { state; predicate; _ } when state = st -> Some predicate
        | StateDriven _ | Ubiquitous _ | StateForbidEmit _ | Temporal _ | EventDriven _ -> None)
      elab.rules
  in
  let params_for ev_name =
    match List.find_opt (fun (s : signature) -> s.sig_name = ev_name) elab.events with
    | None -> []
    | Some ev ->
        List.map
          (fun (p, t) ->
            let sort = Smt.Symbolic.sort_of_ty env t in
            (p, Z3.Expr.mk_const_s ctx ("ev_" ^ ev_name ^ "_" ^ p) sort))
          ev.sig_params
  in
  let is_care st ev_name guard_opt =
    let solver = Z3.Solver.mk_solver ctx None in
    let ps = params_for ev_name in
    try
      let axioms = Smt.Symbolic.domain_axioms env st_sym in
      let st_eq = Smt.Symbolic.in_state env st_sym st in
      let invs = List.map (Smt.Symbolic.lower env st_sym []) (ub_invs @ state_invs st) in
      let g_fs =
        match guard_opt with Some g -> [ Smt.Symbolic.lower env st_sym ps g ] | None -> []
      in
      Smt.Symbolic.add env solver ((st_eq :: axioms) @ invs @ g_fs);
      Z3.Solver.check solver [] = Z3.Solver.SATISFIABLE
    with _ -> true
  in
  let guards_equiv s1 s2 ev_name g1 g2 =
    if g1 = g2 then true
    else
      let solver = Z3.Solver.mk_solver ctx None in
      let ps = params_for ev_name in
      let e1 = match conjoin g1 with Some e -> e | None -> BoolLit true in
      let e2 = match conjoin g2 with Some e -> e | None -> BoolLit true in
      try
        let axioms = Smt.Symbolic.domain_axioms env st_sym in
        let invs =
          List.map (Smt.Symbolic.lower env st_sym []) (ub_invs @ state_invs s1 @ state_invs s2)
        in
        let z1 = Smt.Symbolic.lower env st_sym ps e1 in
        let z2 = Smt.Symbolic.lower env st_sym ps e2 in
        let diff = Z3.Boolean.mk_not ctx (Z3.Boolean.mk_iff ctx z1 z2) in
        Smt.Symbolic.add env solver ((diff :: axioms) @ invs);
        Z3.Solver.check solver [] = Z3.Solver.UNSATISFIABLE
      with _ -> false
  in
  (is_care, guards_equiv)

(* §7.3: Exact minimum-k partition solver via Z3 SAT when compatibility is non-transitive *)
let solve_min_partition ~states ~is_incompat ~target_pairs : string list list =
  let n = List.length states in
  let st_arr = Array.of_list states in
  let idx_of s =
    Array.to_seqi st_arr |> Seq.fold_left (fun found (i, x) -> if x = s then i else found) 0
  in
  let rec try_k k =
    if k >= n then List.map (fun s -> [ s ]) states
    else
      let ctx = Z3.mk_context [] in
      let solver = Z3.Solver.mk_solver ctx None in
      let x =
        Array.init n (fun i ->
            Array.init k (fun c -> Z3.Boolean.mk_const_s ctx (Printf.sprintf "x_%d_%d" i c)))
      in
      (* Each state in exactly one class *)
      for i = 0 to n - 1 do
        Z3.Solver.add solver [ Z3.Boolean.mk_or ctx (Array.to_list x.(i)) ];
        for c1 = 0 to k - 1 do
          for c2 = c1 + 1 to k - 1 do
            Z3.Solver.add solver
              [ Z3.Boolean.mk_not ctx (Z3.Boolean.mk_and ctx [ x.(i).(c1); x.(i).(c2) ]) ]
          done
        done
      done;
      (* Incompatible pairs cannot share a class *)
      for i = 0 to n - 1 do
        for j = i + 1 to n - 1 do
          if is_incompat st_arr.(i) st_arr.(j) then
            for c = 0 to k - 1 do
              Z3.Solver.add solver
                [ Z3.Boolean.mk_not ctx (Z3.Boolean.mk_and ctx [ x.(i).(c); x.(j).(c) ]) ]
            done
        done
      done;
      (* Closure constraints: if (s1, s2) share a class, their target pair (t1, t2) must share a class *)
      List.iter
        (fun (s1, s2, t1, t2) ->
          if t1 <> t2 then
            let i1 = idx_of s1 and i2 = idx_of s2 and j1 = idx_of t1 and j2 = idx_of t2 in
            let targets_same =
              Z3.Boolean.mk_or ctx
                (List.init k (fun c -> Z3.Boolean.mk_and ctx [ x.(j1).(c); x.(j2).(c) ]))
            in
            for c = 0 to k - 1 do
              let src_same = Z3.Boolean.mk_and ctx [ x.(i1).(c); x.(i2).(c) ] in
              Z3.Solver.add solver [ Z3.Boolean.mk_implies ctx src_same targets_same ]
            done)
        target_pairs;
      match Z3.Solver.check solver [] with
      | Z3.Solver.SATISFIABLE -> (
          match Z3.Solver.get_model solver with
          | None -> try_k (k + 1)
          | Some model ->
              let buckets = Array.make k [] in
              for i = 0 to n - 1 do
                for c = 0 to k - 1 do
                  match Z3.Model.eval model x.(i).(c) true with
                  | Some v when Z3.Boolean.is_true v -> buckets.(c) <- st_arr.(i) :: buckets.(c)
                  | _ -> ()
                done
              done;
              Array.to_list buckets
              |> List.filter_map (fun b -> if b = [] then None else Some (List.rev b)))
      | Z3.Solver.UNSATISFIABLE | Z3.Solver.UNKNOWN -> try_k (k + 1)
  in
  try_k 1

(* §7: Indistinguishable states (proposals only) + per-pair distinguishing reasons,
   with Z3 semantic guard equivalence, don't-care filtering, and SAT partition solver. *)

let outcome_sig = function
  | Reject reason -> Printf.sprintf "reject(%S)" reason
  | Ignore reason -> Printf.sprintf "ignore(%S)" reason
  | Transition { target; updates; commands } ->
      let t = match target with Goto s -> "goto:" ^ s | Stay -> "stay" in
      let u = String.concat "," (List.map (fun (f, e) -> f ^ "=" ^ string_of_expr e) updates) in
      let c = String.concat "," (List.map (fun (cm : command_emit) -> cm.cmd_name) commands) in
      Printf.sprintf "trans(%s;%s;%s)" t u c

let forbids_in (spec : spec) st =
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | StateForbidEmit { state; commands; _ } when state = st ->
          Some (List.sort String.compare commands)
      | StateForbidEmit _ | Ubiquitous _ | StateDriven _ | Temporal _ | EventDriven _ -> None)
    spec.rules
  |> List.sort compare

let state_invs_in (spec : spec) st =
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | StateDriven { state; predicate; _ } when state = st -> Some predicate
      | StateDriven _ | Ubiquitous _ | StateForbidEmit _ | Temporal _ | EventDriven _ -> None)
    spec.rules

(* Care rules applicable in state [st] for event [ev_name], with status == st substituted *)
let care_rules_in (spec : spec) ~is_care st ev_name =
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | EventDriven { event; guard; outcome; _ } when event = ev_name -> (
          let pinned, rest = split_status_guard spec guard in
          match pinned with
          | Some s when s <> st -> None
          | _ -> if is_care st ev_name (conjoin rest) then Some (rest, outcome) else None)
      | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    spec.rules

(* The pairs of states known to be distinguishable, with the first reason found, and the pairs of
   targets that two states reach by identical transitions *)
type distinctions = {
  reasons : (string * string, string) Hashtbl.t;
  mutable target_pairs : (string * string * string * string) list;  (** newest first *)
}

let pair_key a b = if String.compare a b <= 0 then (a, b) else (b, a)

let mark d a b reason =
  let k = pair_key a b in
  if not (Hashtbl.mem d.reasons k) then Hashtbl.add d.reasons k reason

let is_incompat d a b = a <> b && Hashtbl.mem d.reasons (pair_key a b)

(* The reason, if any, two states differ on [ev]; transitions that agree are recorded as target
   pairs *)
let compare_event d spec ~is_care ~guards_equiv s1 s2 (ev : signature) =
  let rs1 = care_rules_in spec ~is_care s1 ev.sig_name in
  let rs2 = care_rules_in spec ~is_care s2 ev.sig_name in
  if List.length rs1 <> List.length rs2 then
    mark d s1 s2
      (Printf.sprintf "on %s, %s has %d care rule(s) while %s has %d" ev.sig_name s1
         (List.length rs1) s2 (List.length rs2))
  else
    List.iter2
      (fun (g1, o1) (g2, o2) ->
        if not (guards_equiv s1 s2 ev.sig_name g1 g2) then
          mark d s1 s2
            (Printf.sprintf "on %s, guards are not equivalent under invariants" ev.sig_name)
        else
          match (o1, o2) with
          | Transition t1, Transition t2 when t1.updates = t2.updates && t1.commands = t2.commands
            ->
              let next1 = match t1.target with Goto s -> s | Stay -> s1 in
              let next2 = match t2.target with Goto s -> s | Stay -> s2 in
              d.target_pairs <- (s1, s2, next1, next2) :: d.target_pairs
          | (Transition _ | Reject _ | Ignore _), (Transition _ | Reject _ | Ignore _) when o1 = o2
            ->
              ()
          | (Transition _ | Reject _ | Ignore _), (Transition _ | Reject _ | Ignore _) ->
              mark d s1 s2
                (Printf.sprintf "on %s, %s does %s while %s does %s" ev.sig_name s1 (outcome_sig o1)
                   s2 (outcome_sig o2)))
      rs1 rs2

(* Base incompatibility: what the states declare, then how they handle each event *)
let mark_base_incompatibilities d (spec : spec) ~is_care ~guards_equiv =
  let terminal_set = match spec.terminal with Some t -> t.terminal_states | None -> [] in
  let payload_of st = Option.value (List.assoc_opt st spec.payloads) ~default:[] in
  List.iter
    (fun s1 ->
      List.iter
        (fun s2 ->
          if String.compare s1 s2 < 0 then
            if List.mem s1 terminal_set <> List.mem s2 terminal_set then
              mark d s1 s2 "one is terminal and the other is not"
            else if payload_of s1 <> payload_of s2 then
              mark d s1 s2 "they declare different payload fields"
            else if forbids_in spec s1 <> forbids_in spec s2 then
              mark d s1 s2 "they have different forbidden-command rules"
            else if state_invs_in spec s1 <> state_invs_in spec s2 then
              mark d s1 s2 "they have different state-driven invariants"
            else
              List.iter
                (fun (ev : signature) ->
                  if not (is_incompat d s1 s2) then
                    compare_event d spec ~is_care ~guards_equiv s1 s2 ev)
                spec.events)
        spec.states)
    spec.states

(* Fixpoint: states whose identical transitions lead to distinguishable targets *)
let propagate_to_targets d =
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (s1, s2, next1, next2) ->
        if (not (is_incompat d s1 s2)) && is_incompat d next1 next2 then (
          mark d s1 s2 (Printf.sprintf "transitions to distinguishable states %s vs %s" next1 next2);
          changed := true))
      d.target_pairs
  done

let state_distinctions_of d states =
  List.concat_map
    (fun s1 ->
      List.filter_map
        (fun s2 ->
          if String.compare s1 s2 < 0 then
            Option.map
              (fun reason -> { state_a = s1; state_b = s2; reason })
              (Hashtbl.find_opt d.reasons (s1, s2))
          else None)
        states)
    states

(* §7.2: compatibility is transitive when no compatible pair a-b, b-c has an incompatible a-c *)
let is_transitive d states =
  List.for_all
    (fun a ->
      List.for_all
        (fun b ->
          List.for_all
            (fun c ->
              not
                (a <> b && b <> c && a <> c
                && (not (is_incompat d a b))
                && (not (is_incompat d b c))
                && is_incompat d a c))
            states)
        states)
    states

let compatible_classes d states =
  let visited = Hashtbl.create 16 in
  let classes = ref [] in
  List.iter
    (fun s1 ->
      if not (Hashtbl.mem visited s1) then (
        let cls =
          List.filter
            (fun s2 -> (not (Hashtbl.mem visited s2)) && (s1 = s2 || not (is_incompat d s1 s2)))
            states
        in
        List.iter (fun s -> Hashtbl.replace visited s true) cls;
        classes := cls :: !classes))
    states;
  List.rev !classes

let merge_state_suggestions merge_classes ~transitive =
  List.mapi
    (fun i cls ->
      let rep = List.hd cls in
      let migrate_stub =
        String.concat "\n"
          (List.mapi (fun i s -> Printf.sprintf "[MIG-%02d] %s -> %s." (i + 1) s rep) cls)
      in
      {
        id = Printf.sprintf "S7-%02d" (i + 1);
        kind = Merge_states;
        rule_ids = [];
        states = cls;
        description =
          Printf.sprintf
            "Proposal: states {%s} are observationally indistinguishable (Z3-checked%s) and may \
             merge into %s"
            (String.concat ", " cls)
            (if transitive then "" else ", SAT-partitioned")
            rep;
        before_text = String.concat ", " cls;
        after_text = Printf.sprintf "%s\n// Draft migration:\n%s" rep migrate_stub;
        basis = [];
      })
    merge_classes

let analyze_states (spec : spec) =
  let states = spec.states in
  let is_care, guards_equiv = z3_guard_checks spec in
  let d = { reasons = Hashtbl.create 32; target_pairs = [] } in
  mark_base_incompatibilities d spec ~is_care ~guards_equiv;
  propagate_to_targets d;
  let distinctions = state_distinctions_of d states in
  let transitive = is_transitive d states in
  let partition =
    if transitive then compatible_classes d states
    else solve_min_partition ~states ~is_incompat:(is_incompat d) ~target_pairs:d.target_pairs
  in
  let merge_classes = List.filter (fun cls -> List.length cls >= 2) partition in
  (merge_state_suggestions merge_classes ~transitive, distinctions)

let analyze ~check_equiv ?(locked_rules = []) (spec : spec) : report =
  let s4 = find_drop_conjuncts ~check_equiv ~locked_rules spec in
  let s56 = find_rule_merges ~check_equiv ~locked_rules spec in
  let s7, state_distinctions = analyze_states spec in
  { domain = spec.domain; suggestions = s4 @ s56 @ s7; state_distinctions; applied = [] }

let replace_rule_lines ~source ~(drop_ids : string list) ~(replace_id : string) ~(new_line : string)
    =
  let lines = String.split_on_char '\n' source in
  let starts_with_id line id =
    let trimmed = String.trim line in
    let tag = "[" ^ id ^ "]" in
    String.length trimmed >= String.length tag && String.sub trimmed 0 (String.length tag) = tag
  in
  let out =
    List.filter_map
      (fun line ->
        if starts_with_id line replace_id then Some new_line
        else if List.exists (starts_with_id line) drop_ids then None
        else Some line)
      lines
  in
  String.concat "\n" out

let bump_version_in_source ~old_version source =
  let new_v = old_version + 1 in
  let re = Str.regexp ("version[ \t]+" ^ string_of_int old_version) in
  try
    ignore (Str.search_forward re source 0);
    Str.replace_first re (Printf.sprintf "version %d" new_v) source
  with Not_found -> (
    let dom_re = Str.regexp "domain[ \t]+[A-Za-z0-9_]+[ \t]*{" in
    try
      ignore (Str.search_forward dom_re source 0);
      let m = Str.matched_string source in
      Str.replace_first dom_re (Printf.sprintf "%s\n  version %d" m new_v) source
    with Not_found -> source)

let apply_safe ~check_equiv ?(locked_rules = []) ?(bump = false) ~source (orig_spec : spec) :
    (string * suggestion list, string) result =
  let rec loop cur_src cur_spec applied_acc =
    let safe =
      find_drop_conjuncts ~check_equiv ~locked_rules cur_spec
      @ find_rule_merges ~check_equiv ~locked_rules cur_spec
    in
    match safe with
    | [] ->
        let final_src =
          if bump && applied_acc <> [] then
            bump_version_in_source ~old_version:orig_spec.version cur_src
          else cur_src
        in
        Ok (final_src, List.rev applied_acc)
    | s :: _ -> (
        let replace_id = List.hd s.rule_ids in
        let drop_ids = List.tl s.rule_ids in
        let next_src =
          replace_rule_lines ~source:cur_src ~drop_ids ~replace_id ~new_line:s.after_text
        in
        match Ears.Parse.spec_of_string next_src with
        | Error e ->
            Error (Printf.sprintf "rewritten spec failed to parse after %s: %s" s.id e.message)
        | Ok next_spec ->
            let is_eq, _ = check_equiv orig_spec next_spec in
            if is_eq then loop next_src next_spec (s :: applied_acc)
            else Error (Printf.sprintf "rewritten spec failed equivalence check after %s" s.id))
  in
  loop source orig_spec []

let to_text (r : report) : string =
  let buf = Buffer.create 512 in
  Printf.bprintf buf "Simplification analysis for %s: %d suggestion(s)\n" r.domain
    (List.length r.suggestions);
  if r.suggestions = [] then Buffer.add_string buf "  No simplifications found.\n"
  else
    List.iter
      (fun (s : suggestion) ->
        Printf.bprintf buf "  [%s] (%s) %s\n" s.id (string_of_kind s.kind) s.description;
        if s.before_text <> "" && s.kind <> Merge_states then (
          Printf.bprintf buf "    - %s\n" s.before_text;
          Printf.bprintf buf "    + %s\n" s.after_text))
      r.suggestions;
  if r.applied <> [] then Printf.bprintf buf "Applied: %s\n" (String.concat ", " r.applied);
  Buffer.contents buf

let to_json (r : report) : Yojson.Safe.t =
  `Assoc
    [
      ("domain", `String r.domain);
      ( "suggestions",
        `List
          (List.map
             (fun (s : suggestion) ->
               `Assoc
                 [
                   ("id", `String s.id);
                   ("kind", `String (string_of_kind s.kind));
                   ("rule_ids", `List (List.map (fun x -> `String x) s.rule_ids));
                   ("states", `List (List.map (fun x -> `String x) s.states));
                   ("description", `String s.description);
                   ("before", `String s.before_text);
                   ("after", `String s.after_text);
                   ("basis", `List (List.map (fun x -> `String x) s.basis));
                 ])
             r.suggestions) );
      ( "state_distinctions",
        `List
          (List.map
             (fun (d : state_distinction) ->
               `Assoc
                 [
                   ("state_a", `String d.state_a);
                   ("state_b", `String d.state_b);
                   ("reason", `String d.reason);
                 ])
             r.state_distinctions) );
      ("applied", `List (List.map (fun x -> `String x) r.applied));
    ]
