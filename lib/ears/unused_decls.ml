(* Warnings for declarations nothing refers to. *)

open Ast
open Finding
open Typecheck_env

(* The names an expression reads; a predicate call reads the fields of the
   predicate's body *)
let expr_vars (spec : spec) acc e =
  fold_expr
    (fun acc x ->
      match (var_name x, call_of x) with
      | Some v, _ -> v :: acc
      | None, Some (fn, _) -> (
          match find_predicate fn spec.predicates with
          | Some p -> predicate_fields spec p @ acc
          | None -> acc)
      | None, None -> acc)
    acc e

(* The predicates an expression calls *)
let expr_calls acc e = List.rev_append (calls e) acc

(* What one rule refers to *)
type usage = {
  handles : string option;  (** event *)
  params : string list;
  reads : string list;  (** variables, params included *)
  writes : string list;  (** fields *)
  emits : string list;
  forbids : string list;
}

let usage_of (spec : spec) (rule : rule) =
  let none = { handles = None; params = []; reads = []; writes = []; emits = []; forbids = [] } in
  match rule.kind with
  | Ubiquitous { predicate; _ } | StateDriven { predicate; _ } ->
      { none with reads = expr_vars spec [] predicate }
  | StateForbidEmit { commands; _ } -> { none with forbids = commands }
  | Temporal pattern ->
      let ruled_out =
        match pattern with Absence { never; _ } -> never | Precedence { occurs; _ } -> occurs
      in
      {
        none with
        forbids =
          List.filter_map (function Emits c -> Some c | Enters _ | Accepts _ -> None) ruled_out;
      }
  | EventDriven { event; params; guard; outcome; _ } ->
      let updates, commands =
        match outcome with
        | Transition { updates; commands; _ } -> (updates, commands)
        | Reject _ | Ignore _ -> ([], [])
      in
      let exprs =
        Option.to_list guard @ List.map snd updates
        @ List.concat_map (fun (c : command_emit) -> c.cmd_args) commands
      in
      {
        none with
        handles = Some event;
        params = List.map fst params;
        reads = List.fold_left (expr_vars spec) [] exprs;
        writes =
          List.map
            (fun (f, _) -> match split_dotted_field f with Some (r, _) -> r | None -> f)
            updates;
        emits = List.map (fun (c : command_emit) -> c.cmd_name) commands;
      }

let warn ?line rule_ids message = Finding.make ?line Warning Unused rule_ids message

(* A field counts as used when some rule reads it (and no param of that
   rule shadows it) or writes it *)
let used_fields usages =
  List.concat_map
    (fun (_, u) -> List.filter (fun v -> not (List.mem v u.params)) u.reads @ u.writes)
    usages

let unused_events (spec : spec) usages =
  let handled = List.filter_map (fun (_, u) -> u.handles) usages in
  List.filter_map
    (fun s ->
      if List.mem s.sig_name handled then None
      else
        Some
          (warn ~line:s.sig_line []
             (Printf.sprintf "event %s is declared but no rule handles it" s.sig_name)))
    spec.events

let unused_commands (spec : spec) usages =
  let emitted = List.concat_map (fun (_, u) -> u.emits) usages in
  List.filter_map
    (fun s ->
      if List.mem s.sig_name emitted then None
      else
        let forbidding =
          List.filter_map
            (fun ((r : rule), u) -> if List.mem s.sig_name u.forbids then Some r.id else None)
            usages
        in
        let message =
          match forbidding with
          | [] -> Printf.sprintf "command %s is declared but never emitted" s.sig_name
          | ids ->
              Printf.sprintf "command %s is never emitted, so forbidding it (%s) has no effect"
                s.sig_name (String.concat ", " ids)
        in
        Some (warn ~line:s.sig_line forbidding message))
    spec.commands

let unused_fields (spec : spec) usages =
  let used = used_fields usages in
  List.filter_map
    (fun (f, _) ->
      if f = state_field || List.mem f used then None
      else
        Some
          (warn []
             (match field_states spec f with
             | [] ->
                 Printf.sprintf "field %s of entity %s is never read or written" f spec.entity_name
             | states ->
                 Printf.sprintf "field %s of state %s is never read or written" f
                   (String.concat ", " states))))
    spec.fields

(* Rules must list every declared param, so a param one rule ignores is
   normal; it is unused only when no rule for the event reads it. *)
let unused_event_params (spec : spec) usages =
  List.concat_map
    (fun s ->
      let handlers = List.filter (fun (_, u) -> u.handles = Some s.sig_name) usages in
      let reads = List.concat_map (fun (_, u) -> u.reads) handlers in
      if handlers = [] then []
      else
        List.filter_map
          (fun (p, _) ->
            if List.mem p reads then None
            else
              Some
                (warn ~line:s.sig_line
                   (List.map (fun ((r : rule), _) -> r.id) handlers)
                   (Printf.sprintf "param %s of event %s is never used by the rules that handle it"
                      p s.sig_name)))
          s.sig_params)
    spec.events

(* The expressions a rule evaluates *)
let rule_expressions (r : rule) =
  match r.kind with
  | Ubiquitous { predicate; _ } | StateDriven { predicate; _ } -> [ predicate ]
  | StateForbidEmit _ | Temporal _ -> []
  | EventDriven { guard; outcome; _ } -> (
      Option.to_list guard
      @
      match outcome with
      | Transition { updates; commands; _ } ->
          List.map snd updates @ List.concat_map (fun (c : command_emit) -> c.cmd_args) commands
      | Reject _ | Ignore _ -> [])

(* The functions and predicates some expression of the spec calls *)
let called_names (spec : spec) =
  List.fold_left expr_calls []
    (Option.to_list spec.initial.init_where
    @ List.map (fun p -> p.pred_body) spec.predicates
    @ List.concat_map rule_expressions spec.rules)

(* A predicate is used when a rule, the initial predicate or another
   predicate calls it *)
let unused_predicates (spec : spec) ~called =
  List.concat_map
    (fun p ->
      let unused_params =
        let reads = expr_vars spec [] p.pred_body in
        List.filter_map
          (fun (x, _) ->
            if List.mem x reads then None
            else
              Some
                (warn ~line:p.pred_line []
                   (Printf.sprintf "param %s of predicate %s is never used" x p.pred_name)))
          p.pred_params
      in
      if is_linked p.pred_name then []
      else if List.mem p.pred_name called then unused_params
      else
        warn ~line:p.pred_line []
          (Printf.sprintf "predicate %s is defined but never used" p.pred_name)
        :: unused_params)
    spec.predicates

(* A constant or configuration value is used when an expression of the
   spec reads it, other than its own declaration *)
let read_by_others (spec : spec) name =
  let reads e = List.mem name (Ast.expr_vars [] e) in
  List.exists reads
    (Option.to_list spec.initial.init_where
    @ List.map (fun p -> p.pred_body) spec.predicates
    @ List.filter_map
        (fun c -> if c.const_name = name then None else Some c.const_value)
        spec.consts
    @ List.concat_map
        (fun c -> if c.config_name = name then [] else Option.to_list c.config_where)
        spec.configs
    @ List.concat_map rule_expressions spec.rules)

let unused_constants (spec : spec) =
  List.filter_map
    (fun c ->
      if is_linked c.const_name || read_by_others spec c.const_name then None
      else
        Some
          (warn ~line:c.const_line []
             (Printf.sprintf "constant %s is declared but never used" c.const_name)))
    spec.consts
  @ List.filter_map
      (fun c ->
        if read_by_others spec c.config_name then None
        else
          Some
            (warn ~line:c.config_line []
               (Printf.sprintf "configuration value %s is declared but never used" c.config_name)))
      spec.configs

(* A pure function is used when an expression of the spec calls it *)
let unused_fns (spec : spec) ~called =
  List.filter_map
    (fun f ->
      if List.mem f.fn_name called then None
      else
        Some
          (warn ~line:f.fn_line []
             (Printf.sprintf "pure function %s is declared but never called" f.fn_name)))
    spec.fns

(* Held resources must be released by the end of the lifecycle; without
   terminal states it never ends, and nothing is checked *)
let unreleasable_obligations (spec : spec) =
  match spec.terminal with
  | Some _ -> []
  | None ->
      List.filter_map
        (fun o ->
          match
            List.filter_map
              (function Acquire r -> Some r | Release _ | Release_all _ -> None)
              o.effects
          with
          | [] -> None
          | acquired ->
              Some
                (warn ~line:o.effect_line []
                   (Printf.sprintf
                      "command %s acquires %s, but the spec declares no terminal states, so \
                       nothing checks that it is released: declare where the lifecycle ends with \
                       `terminal`"
                      o.effect_command (String.concat " and " acquired))))
        spec.obligations

(* A named type is used when something declared has it *)
let unused_types (spec : spec) =
  let rec names acc = function
    | TNamed n -> n.named_name :: acc
    | TSet t -> names acc t
    | TMap (k, v) -> names (names acc k) v
    | TInt | TBool | TString | TState _ | TRef _ | TEnum _ -> acc
  in
  let typed =
    List.fold_left names []
      (List.map snd spec.fields
      @ List.concat_map (fun s -> List.map snd s.sig_params) (spec.events @ spec.commands)
      @ List.map (fun c -> c.const_ty) spec.consts
      @ List.map (fun c -> c.config_ty) spec.configs
      @ List.concat_map (fun p -> List.map snd p.pred_params) spec.predicates)
  in
  List.filter_map
    (fun d ->
      if List.mem d.type_named.named_name typed then None
      else
        Some
          (warn ~line:d.type_line []
             (Printf.sprintf "type %s is declared but nothing has it" d.type_named.named_name)))
    spec.types

let unused_declarations (spec : spec) : finding list =
  let usages = List.map (fun (r : rule) -> (r, usage_of spec r)) spec.rules in
  let called = called_names spec in
  unused_events spec usages @ unused_commands spec usages @ unused_fields spec usages
  @ unused_event_params spec usages @ unused_predicates spec ~called @ unused_constants spec
  @ unused_fns spec ~called @ unreleasable_obligations spec @ unused_types spec
