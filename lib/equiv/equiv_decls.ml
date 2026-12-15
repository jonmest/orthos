open Ears.Ast
module F = Ears.Finding
module Emap = Ears.Equiv_map
module S = Smt.Symbolic
open Equiv_issue

let same_signature (o : spec) (n : spec) (a : signature) (b : signature) =
  List.length a.sig_params = List.length b.sig_params
  && List.for_all2 (fun (p, t) (q, u) -> p = q && same_ty o n t u) a.sig_params b.sig_params

(* Declarations of one kind, matched by name: each must be in both, alike *)
let named ~what ~name ~alike ~text ~line (os : 'a list) (ns : 'a list) =
  let find x xs = List.find_opt (fun y -> name y = name x) xs in
  List.filter_map
    (fun x ->
      match find x ns with
      | None ->
          Some
            (issue ~side:Old ?line:(line `Old x) EquivDeclarationMismatch []
               "the new spec has no %s %s (the old one declares %s)" what (name x) (text `Old x))
      | Some y when not (alike x y) ->
          Some
            (issue ~side:New ?line:(line `New y) EquivDeclarationMismatch []
               "%s %s differs: `%s` in the old spec, `%s` in the new one" what (name x)
               (text `Old x) (text `New y))
      | Some _ -> None)
    os
  @ List.filter_map
      (fun y ->
        match find y os with
        | None ->
            Some
              (issue ~side:New ?line:(line `New y) EquivDeclarationMismatch []
                 "the new spec adds %s %s (`%s`)" what (name y) (text `New y))
        | Some _ -> None)
      ns

(* The rules equiv does not prove, which must stay as written up to the
   state names the map gives: temporal and forbidden emissions *)
let unproved_rules ~map (o : spec) (n : spec) =
  let rename s = Emap.state_image map s in
  let occurrence = function
    | Enters s -> Option.map (fun s -> Enters s) (rename s)
    | (Accepts _ | Emits _) as occ -> Some occ
  in
  let occurrences occs =
    List.fold_right
      (fun occ acc ->
        match (occurrence occ, acc) with
        | Some o, Some acc -> Some (o :: acc)
        | None, _ | _, None -> None)
      occs (Some [])
  in
  let renamed (kind : rule_kind) =
    match kind with
    | Temporal (Absence { after; never; until }) -> (
        match (occurrences after, occurrences never, occurrences until) with
        | Some after, Some never, Some until -> Some (Temporal (Absence { after; never; until }))
        | (Some _ | None), (Some _ | None), (Some _ | None) -> None)
    | Temporal (Precedence { occurs; only_after }) -> (
        match (occurrences occurs, occurrences only_after) with
        | Some occurs, Some only_after -> Some (Temporal (Precedence { occurs; only_after }))
        | (Some _ | None), (Some _ | None) -> None)
    | StateForbidEmit { state; entity; commands } ->
        Option.map (fun state -> StateForbidEmit { state; entity; commands }) (rename state)
    | Ubiquitous _ | StateDriven _ | EventDriven _ -> Some kind
  in
  let unproved (spec : spec) =
    List.filter
      (fun (r : rule) ->
        match r.kind with
        | Temporal _ | StateForbidEmit _ -> true
        | Ubiquitous _ | StateDriven _ | EventDriven _ -> false)
      spec.rules
  in
  let text (r : rule) =
    match r.kind with
    | Temporal p -> string_of_pattern p
    | StateForbidEmit { state; entity; commands } ->
        Printf.sprintf "While in %s, a %s shall not emit %s" state entity
          (String.concat ", " commands)
    | Ubiquitous _ | StateDriven _ | EventDriven _ -> r.id
  in
  named ~what:"rule"
    ~name:(fun (r : rule) -> r.id)
    ~alike:(fun (a : rule) (b : rule) -> renamed a.kind = Some b.kind)
    ~text:(fun _ r -> text r)
    ~line:(fun side (r : rule) -> match side with `Old | `New -> Some r.line)
    (unproved o) (unproved n)

let renamed what before after =
  if before = after then []
  else
    [
      issue ~side:New EquivDeclarationMismatch []
        "the %s is %s in the old spec and %s in the new one" what before after;
    ]

let spec_of o n = function `Old -> o | `New -> n
let no_line _ _ = None
let sig_line _ (s : signature) = Some s.sig_line

let configs (o : spec) (n : spec) =
  named ~what:"configuration value"
    ~name:(fun c -> c.config_name)
    ~alike:(fun a b -> same_ty o n a.config_ty b.config_ty)
    ~text:(fun _ c -> c.config_name ^ ": " ^ string_of_ty c.config_ty)
    ~line:(fun _ c -> Some c.config_line)
    o.configs n.configs

let events (o : spec) (n : spec) =
  named ~what:"event"
    ~name:(fun (s : signature) -> s.sig_name)
    ~alike:(fun a b -> same_signature o n a b && Diff.event_text o a = Diff.event_text n b)
    ~text:(fun side s -> Diff.event_text (spec_of o n side) s)
    ~line:sig_line o.events n.events

let commands (o : spec) (n : spec) =
  named ~what:"command"
    ~name:(fun (s : signature) -> s.sig_name)
    ~alike:(fun a b -> same_signature o n a b && Diff.command_text o a = Diff.command_text n b)
    ~text:(fun side s -> Diff.command_text (spec_of o n side) s)
    ~line:sig_line o.commands n.commands

let pure_fns (o : spec) (n : spec) =
  let text f =
    Printf.sprintf "pure fn %s(%s) -> %s%s%s" f.fn_name
      (String.concat ", " (List.map (fun (p, ty) -> p ^ ": " ^ string_of_ty ty) f.fn_params))
      (string_of_ty f.fn_result)
      (String.concat "" (List.map (fun e -> " requires " ^ string_of_expr e) f.fn_requires))
      (String.concat "" (List.map (fun e -> " ensures " ^ string_of_expr e) f.fn_ensures))
  in
  named ~what:"pure function"
    ~name:(fun f -> f.fn_name)
    ~alike:(fun a b ->
      text a = text b
      && List.length a.fn_params = List.length b.fn_params
      && List.for_all2 (fun (_, t) (_, u) -> same_ty o n t u) a.fn_params b.fn_params
      && same_ty o n a.fn_result b.fn_result)
    ~text:(fun _ f -> text f)
    ~line:(fun _ f -> Some f.fn_line)
    o.fns n.fns

let imports (o : spec) (n : spec) =
  named ~what:"import"
    ~name:(fun i -> i.import_alias)
    ~alike:( = )
    ~text:(fun _ i -> Printf.sprintf "import %S as %s" i.import_path i.import_alias)
    ~line:no_line o.imports n.imports

let terminal ~(map : Emap.t) (o : spec) (n : spec) =
  let is_terminal spec s = List.mem s (terminal_states spec) in
  List.filter_map
    (fun ((c : Emap.clause), (from, into)) ->
      if is_terminal from c.source = is_terminal into c.target then None
      else
        let state_word spec s = if is_terminal spec s then "terminal" else "not terminal" in
        let o_state, n_state = if from == o then (c.source, c.target) else (c.target, c.source) in
        Some
          (issue ~side:New EquivDeclarationMismatch [ c.id ]
             "%s is %s in the old spec, and %s, which %s maps it to, is %s in the new one" o_state
             (state_word o o_state) n_state c.id (state_word n n_state)))
    (List.map (fun c -> (c, (o, n))) map.forward @ List.map (fun c -> (c, (n, o))) map.reverse)

let fields ~(map : Emap.t) (o : spec) (n : spec) =
  let user (spec : spec) =
    List.filter (fun (f, _) -> f <> state_field && not (List.mem f map.touched)) spec.fields
  in
  let scope_differs f =
    List.exists
      (fun (c : Emap.clause) ->
        field_exists_in o ~state:c.source f <> field_exists_in n ~state:c.target f)
      map.forward
  in
  named ~what:"field" ~name:fst
    ~alike:(fun (f, a) (_, b) ->
      same_ty o n a b && is_payload_field o f = is_payload_field n f && not (scope_differs f))
    ~text:(fun side (f, ty) ->
      let spec = spec_of o n side in
      f ^ ": " ^ string_of_ty ty
      ^
      match field_scope spec f with
      | Some states -> " (in " ^ String.concat ", " states ^ ")"
      | None -> "")
    ~line:no_line (user o) (user n)

let at_least_once (o : spec) (n : spec) =
  if List.sort compare o.at_least_once = List.sort compare n.at_least_once then []
  else
    [
      issue ~side:New EquivDeclarationMismatch []
        "the at-least-once events differ: %s in the old spec, %s in the new one"
        (String.concat ", " o.at_least_once)
        (String.concat ", " n.at_least_once);
    ]

let declarations ~(map : Emap.t) (o : spec) (n : spec) =
  renamed "domain" o.domain n.domain
  @ renamed "entity" o.entity_name n.entity_name
  @ configs o n @ events o n @ commands o n @ pure_fns o n @ imports o n @ terminal ~map o n
  @ fields ~map o n @ unproved_rules ~map o n @ at_least_once o n
