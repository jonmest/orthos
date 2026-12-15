(* Checks of one rule against the declarations it refers to. *)

open Ast
open Finding
open Suggest
open Vty
open Typecheck_env
open Infer

let check_entity ctx scope e =
  if e <> ctx.spec.entity_name then
    error ctx scope UnknownName "unknown entity %s%s" e (suggest e [ ctx.spec.entity_name ])

let check_command_name ctx scope c =
  match find_signature c ctx.spec.commands with
  | Some s -> Some s
  | None ->
      error ctx scope UnknownName "undeclared command %s%s" c
        (suggest c (List.map (fun s -> s.sig_name) ctx.spec.commands));
      None

(* A transition sets only fields that exist in the state it leads to,
   and gives a value to every field of a state it enters: set by the rule,
   or carried from the state the guard pins when that state declares the
   field too (a field has one type in every state that declares it). A
   rule that stays in its pinned state keeps the payload. *)
let check_payload_updates ctx scope ~target ~updates =
  let spec = ctx.spec in
  List.iter
    (fun (f, _) ->
      let base_field = match split_dotted_field f with Some (r, _) -> r | None -> f in
      match field_scope spec base_field with
      | None -> ()
      | Some states -> (
          match target with
          | Goto d when List.mem d states -> ()
          | Goto d ->
              error ctx scope FieldOutOfState
                "the rule sets field %s, which exists only in %s, but it leads to %s" f
                (String.concat ", " states) d
          | Stay -> (
              let ok =
                scope.admitted <> [] && List.for_all (fun s -> List.mem s states) scope.admitted
              in
              if not ok then
                match scope.pinned with
                | Some d ->
                    error ctx scope FieldOutOfState
                      "the rule sets field %s, which exists only in %s, but it leads to %s" f
                      (String.concat ", " states) d
                | None ->
                    error ctx scope FieldOutOfState
                      "the rule sets field %s, which exists only in %s, but it stays in whatever \
                       state it fires in; add a top-level `status == S` to its guard"
                      f (String.concat ", " states))))
    updates;
  match target with
  | Stay -> ()
  | Goto t when scope.pinned = Some t -> ()
  | Goto t ->
      List.iter
        (fun (f, _) ->
          let carried =
            scope.admitted <> []
            && List.for_all (fun source -> List.mem_assoc f (payload_of spec source)) scope.admitted
          in
          if not (List.mem_assoc f updates || carried) then
            error ctx scope MissingStateField
              "the rule enters %s but does not set its field %s%s: add `set %s = ...`" t f
              (match scope.pinned with
              | Some source -> Printf.sprintf " (%s has no field %s to carry over)" source f
              | None -> " (the guard does not pin a source state to carry it from)")
              f)
        (payload_of spec t)

(* The effects of a [Transition] outcome, in the rule's scope *)
let check_transition ctx scope ~target ~updates ~commands =
  let spec = ctx.spec in
  (match target with Goto state -> resolve_state ctx scope state | Stay -> ());
  List.iter
    (fun f -> error ctx scope InvalidUpdate "field %s is set more than once" f)
    (duplicates (List.map fst updates));
  check_payload_updates ctx scope ~target ~updates;
  List.iter
    (fun (f, rhs) ->
      if f = state_field then (
        ignore (infer ctx scope rhs);
        error ctx scope InvalidUpdate "%s cannot be set directly; it is the transition target" f)
      else
        match split_dotted_field f with
        | Some (rfield, sub) -> (
            match List.assoc_opt rfield spec.fields with
            | Some (TRef rname) -> (
                match find_record rname spec with
                | Some rd -> (
                    match List.assoc_opt sub rd.record_fields with
                    | Some fty ->
                        let t = infer ctx scope rhs in
                        let fty = vty_of_ty fty in
                        if not (compatible fty t) then
                          error ctx scope TypeMismatch "field %s is %s, but `%s` is %s" f
                            (string_of_vty fty) (string_of_expr rhs) (string_of_vty t)
                    | None ->
                        ignore (infer ctx scope rhs);
                        error ctx scope UnknownName "record %s has no field %s%s" rname sub
                          (suggest sub (List.map fst rd.record_fields)))
                | None ->
                    ignore (infer ctx scope rhs);
                    error ctx scope TypeMismatch "field %s is %s, not a record" rfield rname)
            | Some
                ((TInt | TBool | TString | TState _ | TSet _ | TMap _ | TEnum _ | TNamed _) as other)
              ->
                ignore (infer ctx scope rhs);
                error ctx scope TypeMismatch "field %s is %s, not a record" rfield
                  (string_of_ty other)
            | None ->
                ignore (infer ctx scope rhs);
                error ctx scope UnknownName "unknown field %s in update%s" rfield
                  (suggest rfield (List.map fst spec.fields)))
        | None -> (
            match List.assoc_opt f spec.fields with
            | None ->
                ignore (infer ctx scope rhs);
                error ctx scope UnknownName "unknown field %s in update%s" f
                  (suggest f (List.map fst spec.fields))
            | Some fty ->
                let t = infer ctx scope rhs in
                let fty = vty_of_ty fty in
                if not (compatible fty t) then
                  error ctx scope TypeMismatch "field %s is %s, but `%s` is %s" f
                    (string_of_vty fty) (string_of_expr rhs) (string_of_vty t)))
    updates;
  List.iter
    (fun (ce : command_emit) ->
      let arg_tys = List.map (infer ctx scope) ce.cmd_args in
      match check_command_name ctx scope ce.cmd_name with
      | None -> ()
      | Some s ->
          let n = List.length ce.cmd_args and m = List.length s.sig_params in
          if n <> m then
            error ctx scope SignatureMismatch "command %s takes %d argument%s (%s), got %d"
              ce.cmd_name m
              (if m = 1 then "" else "s")
              (show (List.map fst s.sig_params))
              n
          else
            List.iteri
              (fun i ((fname, fty), t) ->
                let fty = vty_of_ty fty in
                if not (compatible fty t) then
                  error ctx scope TypeMismatch "argument %s of %s is %s, but `%s` is %s" fname
                    ce.cmd_name (string_of_vty fty)
                    (string_of_expr (List.nth ce.cmd_args i))
                    (string_of_vty t))
              (List.combine s.sig_params arg_tys))
    commands

let check_event_rule ctx rule ~event ~params ~guard ~outcome =
  let spec = ctx.spec in
  let scope0 = rule_scope ctx rule in
  (* Params are typed by the declaration; the rule must list the same names *)
  let declared =
    match find_signature event spec.events with
    | Some s -> Some s.sig_params
    | None ->
        error ctx scope0 UnknownName "undeclared event %s%s" event
          (suggest event (List.map (fun s -> s.sig_name) spec.events));
        None
  in
  let scope_params =
    match declared with
    | Some decl ->
        let names = List.map fst params and decl_names = List.map fst decl in
        if names <> decl_names then
          error ctx scope0 SignatureMismatch
            "rule lists %s(%s) but event %s is declared with params (%s)" event (show names) event
            (show decl_names)
        else
          List.iter2
            (fun (p, ty_opt) (_, decl_ty) ->
              match ty_opt with
              | Some t when t <> decl_ty ->
                  error ctx scope0 SignatureMismatch
                    "param %s is declared %s in event %s but annotated %s here" p
                    (string_of_ty decl_ty) event (string_of_ty t)
              | _ -> ())
            params decl;
        (* Rule-local names win so later errors refer to what the rule wrote *)
        List.map
          (fun (p, ty_opt) ->
            match (List.assoc_opt p decl, ty_opt) with
            | Some t, _ -> (p, vty_of_ty t)
            | None, Some t -> (p, vty_of_ty t)
            | None, None -> (p, Any))
          params
    | None ->
        List.map
          (fun (p, ty_opt) -> (p, match ty_opt with Some t -> vty_of_ty t | None -> Any))
          params
  in
  List.iter
    (fun (p, _) ->
      if p = state_field then
        error ctx scope0 DuplicateDeclaration "param %s shadows the implicit state field" p)
    params;
  let scope = { scope0 with params = scope_params } in
  Option.iter (check_bool ctx scope "guard") guard;
  let check_reason what reason =
    if String.trim reason = "" then
      error ctx scope MissingReason "the reason is empty; say why the input is %s" what
  in
  match outcome with
  | Transition { target; updates; commands } ->
      check_transition ctx scope ~target ~updates ~commands
  | Reject reason -> check_reason "rejected" reason
  | Ignore reason -> check_reason "ignored" reason

(* A temporal rule names a bare state or event; anything else is an
   event it does not declare *)
let check_occurrence ctx scope = function
  | Enters s -> resolve_state ctx scope s
  | Emits c -> ignore (check_command_name ctx scope c)
  | Accepts e -> (
      let spec = ctx.spec in
      match find_signature e spec.events with
      | Some _ -> ()
      | None ->
          let hint =
            match find_signature e spec.commands with
            | Some _ -> Printf.sprintf "; %s is a command: write `%s is emitted` or `emit %s`" e e e
            | None -> suggest e (spec.states @ List.map (fun s -> s.sig_name) spec.events)
          in
          error ctx scope UnknownName "%s is no declared state or event%s" e hint)

let check_rule ctx rule =
  let scope = rule_scope ctx rule in
  match rule.kind with
  | Ubiquitous { entity; predicate } ->
      check_entity ctx scope entity;
      check_bool ctx scope "invariant" predicate
  | StateDriven { state; entity; predicate } ->
      resolve_state ctx scope state;
      check_entity ctx scope entity;
      check_bool ctx scope "invariant" predicate
  | StateForbidEmit { state; entity; commands } ->
      resolve_state ctx scope state;
      check_entity ctx scope entity;
      List.iter (fun c -> ignore (check_command_name ctx scope c)) commands
  | Temporal pattern -> List.iter (check_occurrence ctx scope) (pattern_occurrences pattern)
  | EventDriven { event; params; guard; outcome; _ } ->
      check_event_rule ctx rule ~event ~params ~guard ~outcome
