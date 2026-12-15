open Ears.Ast
open Trace_types
open Trace_itf
open Trace_eval

(* An event rule that changes the state, as replay sees it *)
type transition_rule = {
  rule_id : string;
  params : string list;
  guard : expr option;
  target : target;
  updates : (string * expr) list;
  commands : string list;
}

let transition_rules (spec : spec) =
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | EventDriven { params; guard; outcome = Transition { target; updates; commands }; _ } ->
          Some
            {
              rule_id = r.id;
              params = List.map fst params;
              guard;
              target;
              updates;
              commands = List.map (fun (c : command_emit) -> c.cmd_name) commands;
            }
      (* A reject or ignore changes nothing and emits nothing, so it can only
         explain a stutter step. Stutters are accepted without a rule: the
         trace records no events, and an unhandled input stutters too. *)
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          None)
    spec.rules

(* Whether [t] explains the step [s1] -> [s2]: it lands in [s2]'s status,
   emits its commands, keeps every field it does not update, and its guard
   and updates hold. The trace records no event params, so guard conjuncts
   and updates that mention one are assumed to hold (TRACE-02). The guard
   is checked first: it is what makes the updates' map reads safe. *)
let explains ?calls ~(spec : spec) ~state_field ~from_state ~to_state t s1 s2 =
  let states = spec.states in
  let env = s1.fields in
  let lands =
    match t.target with Goto state -> state = to_state | Stay -> from_state = to_state
  in
  (* A payload field of the state left behind is dropped *)
  let kept (f, v) =
    f = state_field || List.mem_assoc f t.updates
    || (not (field_exists_in spec ~state:to_state f))
    || Option.fold ~none:false ~some:(equal_value v) (List.assoc_opt f s2.fields)
  in
  if (not lands) || (not (List.for_all kept s1.fields)) || not (same_set t.commands s2.emitted) then
    Ok false
  else
    (* The conjuncts that pin the state go first: the others may read its
       payload, which only it holds *)
    let conjuncts =
      let reads_payload = mentions_any_var (List.map fst (payload_fields spec.payloads)) in
      let others, payload_reads =
        List.partition
          (fun c -> not (reads_payload c))
          (Option.fold ~none:[] ~some:split_conjuncts t.guard)
      in
      others @ payload_reads
    in
    let* guard_holds =
      for_all_ok
        (fun c -> if mentions_any_var t.params c then Ok true else eval_bool ?calls ~states ~env c)
        conjuncts
    in
    if not guard_holds then Ok false
    else
      for_all_ok
        (fun (fname, rhs) ->
          if mentions_any_var t.params rhs then Ok true
          else
            let* expected = eval_expr ?calls ~states ~env rhs in
            Ok
              (Option.fold ~none:false ~some:(equal_value expected) (List.assoc_opt fname s2.fields)))
        t.updates

(* The first state must satisfy the initial declaration: its state, its
   predicate, and empty Set and Map fields. The invariants are checked with
   every other state. *)
let initial_violations ?calls (spec : spec) ~state_field (first : trace_state) =
  let initial = spec.initial in
  let reason fmt =
    Printf.ksprintf (fun reason -> NotInitial { state_index = first.index; reason }) fmt
  in
  let state =
    let s = get_state_name ~state_field first in
    if s = initial.init_state then []
    else [ reason "it is in %s, but the spec starts in %s" s initial.init_state ]
  in
  let predicate =
    match initial.init_where with
    | None -> []
    | Some p -> (
        match eval_bool ?calls ~states:spec.states ~env:first.fields p with
        | Ok true -> []
        | Ok false -> [ reason "the initial predicate [%s] does not hold" initial_id ]
        | Error error -> [ EvalError { state_index = first.index; rule_id = initial_id; error } ])
  in
  (* The configuration the trace ran under is one the spec allows *)
  let configs =
    List.concat_map
      (fun c ->
        match c.config_where with
        | None -> []
        | Some p -> (
            match eval_bool ~states:spec.states ~env:first.fields p with
            | Ok true -> []
            | Ok false -> [ reason "configuration value %s violates its where" c.config_name ]
            | Error error ->
                [ EvalError { state_index = first.index; rule_id = initial_id; error } ]))
      spec.configs
  in
  let collections =
    List.filter_map
      (fun (f, v) ->
        match (v, List.assoc_opt f spec.fields) with
        | (VSet (_ :: _) | VMap (_ :: _)), Some ty when starts_empty ty ->
            Some (reason "%s is not empty; Set and Map fields start empty" f)
        | (VSet _ | VMap _ | VInt _ | VBool _ | VString _ | VState _ | VEnum _), _ -> None)
      first.fields
  in
  state @ predicate @ configs @ collections

(* The recorded calls that break their function's contract: arguments
   that break a requires clause (the generated core makes no such call), a
   result that breaks an ensures clause, or another result for the same
   arguments earlier in the trace *)
let contract_violations (spec : spec) (trace_states : trace_state list) =
  let first_broken env clauses =
    List.find_opt
      (fun c ->
        match eval_bool ~states:spec.states ~env c with Ok holds -> not holds | Error _ -> false)
      clauses
  in
  let check (seen, found) (st : trace_state) =
    List.fold_left
      (fun (seen, found) (call : call) ->
        let violation broken = ContractViolation { state_index = st.index; call; broken } in
        let impure =
          List.find_map
            (fun (c : call) ->
              if
                c.fn = call.fn
                && List.for_all2 equal_value c.args call.args
                && not (equal_value c.result call.result)
              then Some (violation (Impure c.result))
              else None)
            seen
        in
        let broken =
          match find_fn call.fn spec with
          | None -> None
          | Some f -> (
              let env = List.combine (List.map fst f.fn_params) call.args in
              match first_broken env f.fn_requires with
              | Some c -> Some (violation (Requires c))
              | None ->
                  Option.map
                    (fun c -> violation (Ensures c))
                    (first_broken ((result_name, call.result) :: env) f.fn_ensures))
        in
        (seen @ [ call ], found @ Option.to_list impure @ Option.to_list broken))
      (seen, found) st.calls
  in
  snd (List.fold_left check ([], []) trace_states)

let invariant_violations ~calls (spec : spec) st (rule : rule) predicate =
  match eval_bool ~calls ~states:spec.states ~env:st.fields predicate with
  | Ok true -> []
  | Ok false -> [ InvariantViolation { state_index = st.index; rule_id = rule.id } ]
  | Error error -> [ EvalError { state_index = st.index; rule_id = rule.id; error } ]

(* Declared-state and static-invariant violations at one state *)
let state_violations ~calls (spec : spec) ~state_field st =
  let sname = get_state_name ~state_field st in
  if not (List.mem sname spec.states) then
    [ UnknownState { state_index = st.index; state_name = sname } ]
  else
    List.concat_map
      (fun (rule : rule) ->
        match rule.kind with
        | Ubiquitous { predicate; _ } -> invariant_violations ~calls spec st rule predicate
        | StateDriven { state; predicate; _ } ->
            if sname = state then invariant_violations ~calls spec st rule predicate else []
        | StateForbidEmit _ | Temporal _ | EventDriven _ -> [])
      spec.rules

(* Commands emitted at [st] while in [state_name] *)
let forbidden_emits (spec : spec) ~state_name st =
  List.concat_map
    (fun (rule : rule) ->
      match rule.kind with
      | StateForbidEmit { state; commands; _ } when state = state_name ->
          List.filter_map
            (fun command ->
              if List.mem command commands then
                Some
                  (ForbiddenEmission
                     { state_index = st.index; rule_id = rule.id; state_name; command })
              else None)
            st.emitted
      | StateForbidEmit _ | Temporal _ | Ubiquitous _ | StateDriven _ | EventDriven _ -> [])
    spec.rules

(* Nothing explains the step from [s1] to [s2] unless some transition rule
   does; rules that failed to evaluate are reported instead of an illegal
   transition *)
let transition_violations ~calls (spec : spec) ~state_field s1 s2 ~from_state ~to_state =
  if from_state = to_state && s1.fields = s2.fields && s2.emitted = [] then []
  else
    let outcomes =
      List.map
        (fun t -> (t.rule_id, explains ~calls ~spec ~state_field ~from_state ~to_state t s1 s2))
        (transition_rules spec)
    in
    let matched =
      List.exists (function _, Ok true -> true | _, (Ok false | Error _) -> false) outcomes
    in
    let failures =
      List.filter_map (function rule_id, Error e -> Some (rule_id, e) | _, Ok _ -> None) outcomes
    in
    match (matched, failures) with
    | true, _ -> []
    | false, [] ->
        [
          IllegalTransition
            {
              from_index = s1.index;
              to_index = s2.index;
              from_state;
              to_state;
              emitted = s2.emitted;
            };
        ]
    | false, failures ->
        List.map
          (fun (rule_id, error) -> EvalError { state_index = s1.index; rule_id; error })
          failures

(* The number of consecutive pairs and the violations across them *)
let pair_violations ~calls (spec : spec) ~state_field trace_states =
  let rec go checked acc = function
    | s1 :: (s2 :: _ as rest) ->
        let from_state = get_state_name ~state_field s1 in
        let to_state = get_state_name ~state_field s2 in
        let here =
          forbidden_emits spec ~state_name:from_state s2
          @ transition_violations ~calls spec ~state_field s1 s2 ~from_state ~to_state
        in
        go (checked + 1) (List.rev_append here acc) rest
    | [ _ ] | [] -> (checked, List.rev acc)
  in
  go 0 [] trace_states

(* Replay a list of decoded states against a single (already elaborated) spec.
   When [check_initial] is false (the suffix after a migration), the first
   state is not required to satisfy [spec.initial]. *)
let verify_segment ~check_initial (spec : spec) (trace_states : trace_state list) :
    int * violation list =
  match trace_states with
  | [] -> (0, [])
  | first_st :: _ ->
      let state_field = find_state_field_name spec in
      (* The spec's pure-function calls are evaluated with the ones the trace
         recorded, which must meet their contracts *)
      let calls =
        {
          declared = List.map (fun f -> f.fn_name) spec.fns;
          made = List.concat_map (fun st -> st.calls) trace_states;
        }
      in
      let initial =
        if check_initial then initial_violations ~calls spec ~state_field first_st else []
      in
      let initial_emits =
        if check_initial then
          forbidden_emits spec ~state_name:(get_state_name ~state_field first_st) first_st
        else []
      in
      let transitions_checked, pairs = pair_violations ~calls spec ~state_field trace_states in
      ( transitions_checked,
        contract_violations spec trace_states
        @ initial
        @ List.concat_map (state_violations ~calls spec ~state_field) trace_states
        @ initial_emits @ pairs )

let verify_trace (spec : spec) (json_str : string) : (verify_summary, violation list) result =
  let spec = Ears.Elaborate.spec spec in
  match parse_itf_states spec json_str with
  | Error msg -> Error [ ParseError msg ]
  | Ok [] -> Error [ ParseError "Trace contains no states" ]
  | Ok trace_states -> (
      let transitions_checked, violations = verify_segment ~check_initial:true spec trace_states in
      match violations with
      | [] -> Ok { states_checked = List.length trace_states; transitions_checked }
      | vs -> Error vs)

(* Each side of every configuration change ran under a value its side allows *)
let config_side_violations ~illegal (plan : Ears.Migration_plan.t) (old_spec : spec) s_old s_new =
  List.concat_map
    (fun (c : Ears.Migration_plan.config_change) ->
      List.filter_map
        (fun ((s : trace_state), p, which) ->
          match eval_bool ~states:old_spec.states ~env:s.fields p with
          | Ok true -> None
          | Ok false ->
              Some
                (illegal
                   (Printf.sprintf "[%s]: the %s configuration violates `%s`" c.change_id which
                      (string_of_expr p)))
          | Error error -> Some (EvalError { state_index = s.index; rule_id = c.change_id; error }))
        [ (s_old, c.before, "old"); (s_new, c.after, "new") ])
    plan.config_changes

(* The first clause whose guard holds on the old state's fields *)
let find_clause (old_spec : spec) (s_old : trace_state) clauses =
  let rec go = function
    | [] -> Ok None
    | (c : Ears.Migration_plan.clause) :: rest -> (
        match c.guard with
        | None -> Ok (Some c)
        | Some g -> (
            match eval_bool ~states:old_spec.states ~env:s_old.fields g with
            | Ok true -> Ok (Some c)
            | Ok false -> go rest
            | Error e -> Error (c.id, e)))
  in
  go clauses

(* How one field of the new state must relate to the old state under [c] *)
let field_violations ~illegal (c : Ears.Migration_plan.clause) (old_spec : spec) (new_spec : spec)
    (s_old : trace_state) (s_new : trace_state) (f, src) =
  let eval_failed error = EvalError { state_index = s_old.index; rule_id = c.id; error } in
  let mismatch expected actual what =
    if equal_value expected actual then []
    else
      [
        illegal
          (Printf.sprintf "clause [%s]: %s %s expected %s, got %s" c.id what f
             (string_of_value expected) (string_of_value actual));
      ]
  in
  match List.assoc_opt f s_new.fields with
  | None -> [ illegal (Printf.sprintf "clause [%s]: missing field %s" c.id f) ]
  | Some actual -> (
      match src with
      | Ears.Migration_plan.Carried -> (
          match List.assoc_opt f s_old.fields with
          | Some expected -> mismatch expected actual "carried field"
          | None ->
              [ illegal (Printf.sprintf "clause [%s]: old state lacks carried field %s" c.id f) ])
      | Computed e -> (
          match eval_expr ~states:old_spec.states ~env:s_old.fields e with
          | Ok expected -> mismatch expected actual "field"
          | Error error -> [ eval_failed error ])
      | Empty ->
          let expected =
            match List.assoc_opt f new_spec.fields with
            | Some (TSet _) -> VSet []
            | Some (TMap _) -> VMap []
            | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _) | None ->
                VSet []
          in
          if equal_value expected actual then []
          else
            [
              illegal
                (Printf.sprintf "clause [%s]: new collection field %s must start empty, got %s" c.id
                   f (string_of_value actual));
            ]
      | Host p -> (
          let env = (f, actual) :: s_old.fields in
          match eval_bool ~states:old_spec.states ~env p with
          | Ok true -> []
          | Ok false ->
              [
                illegal
                  (Printf.sprintf "clause [%s]: host field %s = %s violates ensures `%s`" c.id f
                     (string_of_value actual) (string_of_expr p));
              ]
          | Error error -> [ eval_failed error ])
      | Unset -> [ illegal (Printf.sprintf "clause [%s]: field %s is unset" c.id f) ])

(* Check that [s_new] is the result of migrating [s_old] under [plan]:
   non-host fields match the first matching clause's target and expressions,
   and every host field satisfies its [ensures] predicate. *)
let check_migration_step (plan : Ears.Migration_plan.t) (old_spec : spec) (new_spec : spec)
    (s_old : trace_state) (s_new : trace_state) : violation list =
  let from_state = get_state_name ~state_field:(find_state_field_name old_spec) s_old in
  let to_state = get_state_name ~state_field:(find_state_field_name new_spec) s_new in
  let illegal reason =
    IllegalMigration
      { from_index = s_old.index; to_index = s_new.index; from_state; to_state; reason }
  in
  let outside = config_side_violations ~illegal plan old_spec s_old s_new in
  (* The migration's expressions read a changed configuration value's new
     value *)
  let changed =
    List.filter_map
      (fun (c : Ears.Migration_plan.config_change) ->
        Option.map (fun v -> (c.config, v)) (List.assoc_opt c.config s_new.fields))
      plan.config_changes
  in
  let s_old =
    {
      s_old with
      fields = changed @ List.filter (fun (f, _) -> not (List.mem_assoc f changed)) s_old.fields;
    }
  in
  outside
  @
  match find_clause old_spec s_old (Ears.Migration_plan.clauses_of plan from_state) with
  | Error (rule_id, error) -> [ EvalError { state_index = s_old.index; rule_id; error } ]
  | Ok None -> [ illegal (Printf.sprintf "no migration clause matches %s" from_state) ]
  | Ok (Some c) ->
      let target_violations =
        if c.target <> to_state then
          [
            illegal
              (Printf.sprintf "clause [%s] maps to %s, but trace enters %s" c.id c.target to_state);
          ]
        else []
      in
      target_violations
      @ List.concat_map (field_violations ~illegal c old_spec new_spec s_old s_new) c.fields

let verify_migration_trace (plan : Ears.Migration_plan.t) (json_str : string) :
    (verify_summary, violation list) result =
  let open Yojson.Basic.Util in
  let old_spec = Ears.Elaborate.spec plan.old_spec in
  let new_spec = Ears.Elaborate.spec plan.new_spec in
  let v1 = old_spec.version and v2 = new_spec.version in
  if v1 = v2 then
    Error
      [
        ParseError
          (Printf.sprintf
             "migration %s only changes configuration, so both sides are version %d and a trace \
              cannot mark where it migrates"
             plan.name v1);
      ]
  else
    let split_states () =
      try
        let root = Yojson.Basic.from_string json_str in
        let states_json = root |> member "states" |> to_list in
        if states_json = [] then Error "Trace contains no states"
        else
          let rec go idx in_v2 acc_v1 acc_v2 = function
            | [] -> Ok (List.rev acc_v1, List.rev acc_v2)
            | st :: rest -> (
                let state_idx =
                  match st |> member "#meta" with
                  | `Assoc _ as m -> (
                      match m |> member "index" |> to_int_option with Some i -> i | None -> idx)
                  | _ -> idx
                in
                let version =
                  match st |> member "#meta" with
                  | `Assoc _ as m -> m |> member "version" |> to_int_option
                  | _ -> None
                in
                match version with
                | None ->
                    Error
                      (Printf.sprintf "State #%d is missing #meta.version (expected %d or %d)"
                         state_idx v1 v2)
                | Some v when v = v1 ->
                    if in_v2 then
                      Error
                        (Printf.sprintf "State #%d goes back from version %d to version %d"
                           state_idx v2 v1)
                    else
                      let* s = decode_state_json old_spec idx st in
                      go (idx + 1) false (s :: acc_v1) acc_v2 rest
                | Some v when v = v2 ->
                    let* s = decode_state_json new_spec idx st in
                    go (idx + 1) true acc_v1 (s :: acc_v2) rest
                | Some v ->
                    Error
                      (Printf.sprintf "State #%d has #meta.version %d (expected %d or %d)" state_idx
                         v v1 v2))
          in
          go 0 false [] [] states_json
      with
      | Yojson.Json_error msg -> Error ("Invalid JSON: " ^ msg)
      | Type_error (msg, _) -> Error ("ITF schema error: " ^ msg)
    in
    match split_states () with
    | Error msg -> Error [ ParseError msg ]
    | Ok (prefix, suffix) -> (
        let t1, v_prefix = verify_segment ~check_initial:true old_spec prefix in
        let t_mig, v_mig =
          match (List.rev prefix, suffix) with
          | s_old :: _, s_new :: _ -> (1, check_migration_step plan old_spec new_spec s_old s_new)
          | _ -> (0, [])
        in
        let t2, v_suffix = verify_segment ~check_initial:(prefix = []) new_spec suffix in
        let all_vs = v_prefix @ v_mig @ v_suffix in
        match all_vs with
        | [] ->
            Ok
              {
                states_checked = List.length prefix + List.length suffix;
                transitions_checked = t1 + t_mig + t2;
              }
        | vs -> Error vs)
