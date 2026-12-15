module Ts = Transition_system

type origin = Reached of int | Satisfies_invariants
type t = { origin : origin; pre : Ears.Finding.witness; step : Ears.Finding.step }

(* The entity fields (not the state) a transition rule reads or writes, in
   declaration order: what its example shows *)
let reads (spec : Ears.Ast.spec) rule_id =
  let open Ears.Ast in
  let rec vars acc e =
    fold_expr
      (fun acc x ->
        match (var_name x, call_of x) with
        | Some v, _ -> if List.mem v acc then acc else v :: acc
        | None, Some (fn, _) -> (
            (* a named predicate reads what its body reads *)
            match List.find_opt (fun p -> p.pred_name = fn) spec.predicates with
            | Some p -> vars acc p.pred_body
            | None -> acc)
        | None, None -> acc)
      acc e
  in
  List.concat_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { guard; outcome = Transition { updates; commands; _ }; _ }
        when rule.id = rule_id ->
          let read =
            Option.to_list guard @ List.map snd updates
            @ List.concat_map (fun (c : command_emit) -> c.cmd_args) commands
          in
          let used = List.fold_left vars (List.map fst updates) read in
          List.filter_map
            (fun (name, _) -> if name <> state_field && List.mem name used then Some name else None)
            spec.fields
      | EventDriven { outcome = Transition _ | Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          [])
    spec.rules

(* Map entries that [rule_id] looks up or checks membership in: minimizing
   their values keeps map examples deterministic across Z3 versions *)
let map_entry_terms sym (spec : Ears.Ast.spec) pre params rule_id =
  let open Ears.Ast in
  let is_dyn_map name =
    match List.assoc_opt name spec.fields with
    | Some (TMap (TEnum _, _)) -> false
    | Some (TMap ((TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TNamed _), _)) ->
        true
    | Some (TInt | TBool | TString | TState _ | TSet _ | TRef _ | TEnum _ | TNamed _) | None ->
        false
  in
  let entry = function
    | (In (k, Var m) | Index (Var m, k)) when is_dyn_map m -> Some (Index (Var m, k))
    | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
    | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
        None
  in
  let rec collect acc e =
    fold_expr
      (fun acc x ->
        match (entry x, call_of x) with
        | Some term, _ -> term :: acc
        | None, Some (fn, _) -> (
            match List.find_opt (fun p -> p.pred_name = fn) spec.predicates with
            | Some p -> collect acc p.pred_body
            | None -> acc)
        | None, None -> acc)
      acc e
  in
  List.concat_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { guard; outcome = Transition { updates; commands; _ }; _ }
        when rule.id = rule_id ->
          let exprs =
            Option.to_list guard @ List.map snd updates
            @ List.concat_map (fun (c : command_emit) -> c.cmd_args) commands
          in
          List.fold_left collect [] exprs |> List.rev |> List.map (Symbolic.lower sym pre params)
      | EventDriven { outcome = Transition _ | Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          [])
    spec.rules

(* The smallest path of [length] steps whose last step fires the rule,
   from a valid initial state or, without [init], from any state that
   satisfies the invariants *)
let smallest_path ts ~init ~length ~event rule_id =
  let sym = Ts.symbolic ts in
  let spec = Symbolic.spec sym in
  let states = List.init (length + 1) (fun i -> Symbolic.fresh_state sym ~tag:(string_of_int i)) in
  let steps = List.init length (fun i -> Ts.fresh_step ts ~tag:(string_of_int i)) in
  let s0 = List.hd states in
  let initial =
    if init then [ Ts.init ts s0 ]
    else Symbolic.domain_axioms sym s0 @ List.map snd (Symbolic.invariants sym s0)
  in
  let transitions =
    List.mapi (fun i step -> Ts.trans ts (List.nth states i) step (List.nth states (i + 1))) steps
  in
  let last = length - 1 in
  let fires = Ts.fires ts (List.nth states last) (List.nth steps last) rule_id in
  (* Only what the example shows: the state before the last step, and that
     step's params. Earlier steps are free: they matter only through the
     state they lead to. *)
  let pre = List.nth states last and step = List.nth steps last in
  let params = Ts.params_of step event in
  let shown =
    List.concat_map (Symbolic.field_terms pre) (reads spec rule_id)
    @ List.map snd params
    @ map_entry_terms sym spec pre params rule_id
  in
  Option.map
    (fun model -> Ts.read_path ts model ~states ~steps)
    (Minimal.model sym ((fires :: initial) @ transitions) ~shown)

(* The example at the end of a path: the state before its last step, and
   that step *)
let of_path ts origin (path : Ears.Finding.counterexample) =
  let spec = Symbolic.spec (Ts.symbolic ts) in
  let rec last_step before = function
    | [] -> None
    | [ step ] -> Some (before, step)
    | (step : Ears.Finding.step) :: rest -> last_step step.state rest
  in
  Option.map
    (fun (pre, step) ->
      let pre =
        match origin with
        | Reached _ -> pre
        | Satisfies_invariants ->
            List.filter
              (fun (name, _) ->
                match List.assoc_opt name spec.fields with
                | Some ty -> Ears.Ast.is_shown_in_full ty
                | None -> false)
              pre
      in
      { origin; pre; step })
    (last_step path.initial path.steps)

let for_rules ts ~depth ids =
  let reached =
    if depth <= 0 then []
    else
      Bmc.search ts ~depth
        (List.map (fun id -> Bmc.At_step (id, fun s e -> Ts.fires ts s e id)) ids)
  in
  let spec = Symbolic.spec (Ts.symbolic ts) in
  let event_of id =
    List.find_map
      (fun (rule : Ears.Ast.rule) ->
        match rule.kind with
        | EventDriven { event; _ } when rule.id = id -> Some event
        | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
      spec.rules
  in
  let example id event =
    match List.assoc_opt id reached with
    | Some (Bmc.Reached found | Bmc.Reached_reordered { path = found; _ }) ->
        let length = List.length found.steps in
        (* The minimised path replaces the one found, which only has to be
           shortest *)
        let path = Option.value (smallest_path ts ~init:true ~length ~event id) ~default:found in
        of_path ts (Reached length) path
    | Some (Bmc.Unreached | Bmc.Gave_up _) | None ->
        Option.bind
          (smallest_path ts ~init:false ~length:1 ~event id)
          (of_path ts Satisfies_invariants)
  in
  List.map (fun id -> (id, Option.bind (event_of id) (example id))) ids
