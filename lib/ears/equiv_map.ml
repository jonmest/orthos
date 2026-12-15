(* Resolution of an equivalence map against the old and the new spec:
   implicit identities, the reverse witness, the value of every field in
   every clause, and the static findings *)

open Ast
module M = Migration_ast
module E = Equiv_ast

type clause = {
  id : string;
  implicit : bool;
  source : string;
  guard : expr option;
  target : string;
  fields : (string * Migration_plan.source) list;
  line : int option;
}

type t = { forward : clause list; reverse : clause list; touched : string list }

let implicit_id ~direction state =
  match direction with `Forward -> "EQ-=" ^ state | `Reverse -> "EQ-<" ^ state

let state_image map state =
  match List.filter (fun c -> c.source = state) map.forward with
  | [] -> None
  | c :: rest -> if List.for_all (fun c' -> c'.target = c.target) rest then Some c.target else None

let renames_no_state map = List.for_all (fun c -> c.source = c.target) (map.forward @ map.reverse)

(* Names appearing more than once, in first-occurrence order *)
let duplicates names =
  let rec go seen dups = function
    | [] -> List.rev dups
    | n :: rest ->
        if List.mem n seen && not (List.mem n dups) then go seen (n :: dups) rest
        else go (n :: seen) dups rest
  in
  go [] [] names

let distinct xs = List.fold_left (fun acc x -> if List.mem x acc then acc else acc @ [ x ]) [] xs

(* The parser reads [E::V] as a sub-machine state; an enum of the spec
   resolves it *)
let resolve_enums (spec : spec) =
  map_expr (function
    | QualState (name, value) when Option.is_some (find_enum name spec) -> EnumLit (name, value)
    | ( Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
      | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
        e)

let rec mentions_state_type = function
  | TState _ -> true
  | TSet t -> mentions_state_type t
  | TMap (k, v) -> mentions_state_type k || mentions_state_type v
  | TNamed n -> mentions_state_type n.named_base
  | TInt | TBool | TString | TRef _ | TEnum _ -> false

(* The spec declares a state-typed value besides the status: a field, an
   event or command param, or a configuration value *)
let has_state_values (spec : spec) =
  let params sigs = List.concat_map (fun s -> List.map snd s.sig_params) sigs in
  List.exists mentions_state_type
    (List.filter_map (fun (f, ty) -> if f = state_field then None else Some ty) spec.fields
    @ params spec.events @ params spec.commands
    @ List.map (fun c -> c.config_ty) spec.configs)

(* One direction of the map: from the states of [from] to those of [into] *)
type side = { from : spec; into : spec; from_imports : (string * spec) list }

(* An explicit clause, as the file writes it *)
type written = {
  w_id : string;
  w_line : int;
  w_source : string;
  w_guard : expr option;
  w_target : string;
  w_sets : M.assignment list;
}

let fields_of (spec : spec) = List.filter (fun (f, _) -> f <> state_field) spec.fields

let report findings ?line kind ids fmt =
  Printf.ksprintf
    (fun message -> findings := Finding.make ?line Error kind ids message :: !findings)
    fmt

let add_findings findings found = findings := List.rev_append found !findings

(* A value of a field of [side.into], computed over the fields of
   [side.from] in [state]. A field of an enum the other spec does not
   declare alike takes one of its literals. *)
let check_value findings side ~id ~line ?state field ty (a : M.assignment) =
  match a.value with
  | M.Host _ ->
      report findings ~line EquivMapInvalid [ id ]
        "field %s takes a host value: an equivalence map computes every value, so set it to an \
         expression"
        field;
      None
  | M.Value e -> (
      match ty with
      | TEnum enum when not (enum_alike side.from side.into enum) -> (
          match resolve_enums side.into e with
          | EnumLit (en, v) when en = enum && List.mem v (enum_values side.into enum) ->
              Some (EnumLit (en, v))
          | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
          | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
              report findings ~line TypeMismatch [ id ]
                "field %s is %s, which the spec it is read from does not declare alike: set it to \
                 one of its values (%s::...)"
                field enum enum;
              None)
      | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ ->
          let e = resolve_enums side.from e in
          add_findings findings
            (Typecheck.check_expr ~imported_specs:side.from_imports ?state ~convert:true side.from
               ~ids:[ id ] ~line ~what:("field " ^ field) ~expected:ty e);
          Some e)

(* The sets of a clause of [side] to [target] (or a global set, without
   one), each checked *)
let check_sets findings side ~id ~line ?state ?target (sets : M.assignment list) =
  List.iter
    (fun f -> report findings ~line InvalidUpdate [ id ] "field %s is set more than once" f)
    (duplicates (List.map (fun (a : M.assignment) -> a.field) sets));
  List.filter_map
    (fun (a : M.assignment) ->
      if a.field = state_field then (
        report findings ~line InvalidUpdate [ id ]
          "%s cannot be set; it is the target state of the clause" a.field;
        None)
      else
        match List.assoc_opt a.field (fields_of side.into) with
        | None ->
            report findings ~line UnknownName [ id ] "the spec mapped to has no field %s%s" a.field
              (Typecheck.suggest a.field (List.map fst (fields_of side.into)));
            None
        | Some ty -> (
            match target with
            | Some t
              when List.mem t side.into.states && not (field_exists_in side.into ~state:t a.field)
              ->
                report findings ~line FieldOutOfState [ id ] "field %s exists only in %s, not in %s"
                  a.field
                  (String.concat ", " (field_states side.into a.field))
                  t;
                None
            | Some _ | None ->
                Option.map
                  (fun e -> (a.field, e))
                  (check_value findings side ~id ~line ?state a.field ty a)))
    sets

(* What the file's items say: the explicit clauses of each direction, the global sets and the
   dropped fields *)
type items = {
  forward_written : written list;
  reverse_written : written list;
  globals : (string * expr) list;
  dropped : string list;
}

let collect_items findings ~old_spec ~forward_side items =
  let forward_written, reverse_written, globals, dropped =
    List.fold_left
      (fun (fw, rv, gl, dr) (item : E.item) ->
        let written source guard target sets =
          {
            w_id = item.id;
            w_line = item.line;
            w_source = source;
            w_guard = guard;
            w_target = target;
            w_sets = sets;
          }
        in
        match item.kind with
        | E.Forward (M.Clause { source; guard; target; sets }) ->
            (fw @ [ written source guard target sets ], rv, gl, dr)
        | E.Reverse { source; guard; target; sets } ->
            (fw, rv @ [ written source guard target sets ], gl, dr)
        | E.Forward (M.Global_set sets) ->
            (fw, rv, gl @ check_sets findings forward_side ~id:item.id ~line:item.line sets, dr)
        | E.Forward (M.Drop fields) ->
            List.iter
              (fun f ->
                if not (List.mem_assoc f (fields_of old_spec)) then
                  report findings ~line:item.line UnknownName [ item.id ]
                    "the old spec has no field %s%s" f
                    (Typecheck.suggest f (List.map fst (fields_of old_spec))))
              fields;
            (fw, rv, gl, dr @ fields)
        | E.Forward (M.Config_change { config; _ }) ->
            report findings ~line:item.line EquivMapInvalid [ item.id ]
              "an equivalence map cannot change configuration value %s: both specs run under the \
               same configuration"
              config;
            (fw, rv, gl, dr))
      ([], [], [], []) items
  in
  { forward_written; reverse_written; globals; dropped }

let report_repeated_globals findings items globals =
  List.iter
    (fun f ->
      let line =
        List.find_map
          (fun (i : E.item) ->
            match i.kind with
            | E.Forward (M.Global_set sets)
              when List.exists (fun (a : M.assignment) -> a.field = f) sets ->
                Some i.line
            | E.Forward (M.Global_set _ | M.Clause _ | M.Drop _ | M.Config_change _) | E.Reverse _
              ->
                None)
          items
      in
      report findings ?line EquivMapInvalid [] "field %s is set by more than one global set" f)
    (duplicates (List.map fst globals))

let report_item_problems findings ~old_spec ~new_spec ~file ~items =
  Option.iter
    (fun (f : E.t) ->
      List.iter
        (fun (spec : spec) ->
          if spec.domain <> f.name then
            report findings EquivMapInvalid [] "the map is for %s, but %s declares domain %s" f.name
              (if spec == old_spec then "the old spec" else "the new spec")
              spec.domain)
        [ old_spec; new_spec ])
    file;
  List.iter
    (fun id ->
      let lines =
        List.filter_map (fun (i : E.item) -> if i.id = id then Some i.line else None) items
      in
      report findings ~line:(List.nth lines 1) DuplicateRuleId [ id ] "rule ID %s is used %d times"
        id (List.length lines))
    (duplicates (List.map (fun (i : E.item) -> i.id) items))

(* An explicit clause of [side]: its states exist, its guard and sets
   check *)
let check_clause findings ~old_spec side (w : written) =
  let known what states name =
    if not (List.mem name states) then
      report findings ~line:w.w_line UnknownName [ w.w_id ] "the %s spec has no state %s%s" what
        name (Typecheck.suggest name states)
  in
  let from_name = if side.from == old_spec then "old" else "new"
  and into_name = if side.into == old_spec then "old" else "new" in
  known from_name side.from.states w.w_source;
  known into_name side.into.states w.w_target;
  let state = if List.mem w.w_source side.from.states then Some w.w_source else None in
  let guard = Option.map (resolve_enums side.from) w.w_guard in
  Option.iter
    (fun g ->
      add_findings findings
        (Typecheck.check_expr ~imported_specs:side.from_imports ?state side.from ~ids:[ w.w_id ]
           ~line:w.w_line ~what:"the guard" ~expected:TBool g))
    guard;
  let target = if List.mem w.w_target side.into.states then Some w.w_target else None in
  (w, guard, check_sets findings side ~id:w.w_id ~line:w.w_line ?state ?target w.w_sets)

let fields_for side ~dropped ~source ~target ~sets ~globals =
  List.filter (fun (f, _) -> field_exists_in side.into ~state:target f) (fields_of side.into)
  |> List.map (fun (f, ty) ->
      let value =
        match (List.assoc_opt f sets, List.assoc_opt f globals) with
        | Some e, (Some _ | None) | None, Some e -> Migration_plan.Computed e
        | None, None ->
            let carried =
              (not (List.mem f dropped))
              && field_exists_in side.from ~state:source f
              &&
              match List.assoc_opt f (fields_of side.from) with
              | Some from_ty -> same_representation side.from side.into from_ty ty
              | None -> false
            in
            if carried then Migration_plan.Carried else Migration_plan.Unset
      in
      (f, value))

let clause ~id ~implicit ~source ~guard ~target ~line fields =
  { id; implicit; source; guard; target; fields; line }

(* The forward clauses, one per written clause of each old state; a state without one maps to
   the new state of the same name *)
let forward_clauses findings ~old_spec ~new_spec ~forward_side ~dropped ~globals forward_checked =
  List.concat_map
    (fun state ->
      match List.filter (fun ((w : written), _, _) -> w.w_source = state) forward_checked with
      | [] ->
          if List.mem state new_spec.states then
            [
              clause
                ~id:(implicit_id ~direction:`Forward state)
                ~implicit:true ~source:state ~guard:None ~target:state ~line:None
                (fields_for forward_side ~dropped ~source:state ~target:state ~sets:[] ~globals);
            ]
          else (
            report findings EquivMapInvalid []
              "old state %s has no clause, and the new spec has no state %s: map it with [ID] %s \
               -> NewState."
              state state state;
            [])
      | mine ->
          List.filter_map
            (fun ((w : written), guard, sets) ->
              if List.mem w.w_target new_spec.states then
                Some
                  (clause ~id:w.w_id ~implicit:false ~source:state ~guard ~target:w.w_target
                     ~line:(Some w.w_line)
                     (fields_for forward_side ~dropped ~source:state ~target:w.w_target ~sets
                        ~globals))
              else None)
            mine)
    old_spec.states

(* The reverse clauses; a new state without one stands for the one old state that maps to it *)
let reverse_clauses findings ~old_spec ~new_spec ~reverse_side ~forward reverse_checked =
  List.concat_map
    (fun state ->
      match List.filter (fun ((w : written), _, _) -> w.w_source = state) reverse_checked with
      | [] -> (
          match
            distinct
              (List.filter_map (fun c -> if c.target = state then Some c.source else None) forward)
          with
          | [ source ] ->
              [
                clause
                  ~id:(implicit_id ~direction:`Reverse state)
                  ~implicit:true ~source:state ~guard:None ~target:source ~line:None
                  (fields_for reverse_side ~dropped:[] ~source:state ~target:source ~sets:[]
                     ~globals:[]);
              ]
          | [] ->
              report findings EquivMapInvalid []
                "no clause maps an old state to new state %s, so no old state stands for it: map \
                 one there, or add [ID] reverse %s -> OldState."
                state state;
              []
          | sources ->
              report findings EquivMapInvalid []
                "new state %s merges old states %s, so a reverse clause must say which one it \
                 stands for: add [ID] reverse %s -> %s."
                state (String.concat ", " sources) state (List.hd sources);
              [])
      | mine ->
          List.filter_map
            (fun ((w : written), guard, sets) ->
              if List.mem w.w_target old_spec.states then
                Some
                  (clause ~id:w.w_id ~implicit:false ~source:state ~guard ~target:w.w_target
                     ~line:(Some w.w_line)
                     (fields_for reverse_side ~dropped:[] ~source:state ~target:w.w_target ~sets
                        ~globals:[]))
              else None)
            mine)
    new_spec.states

(* A field of [into] that a clause leaves without a value *)
let report_missing_values findings what (into : spec) clauses =
  List.iter
    (fun (f, ty) ->
      let lacking =
        List.filter
          (fun c ->
            match List.assoc_opt f c.fields with
            | Some Migration_plan.Unset -> true
            | Some (Migration_plan.Carried | Computed _ | Host _ | Empty) | None -> false)
          clauses
      in
      match lacking with
      | [] -> ()
      | c :: _ ->
          report findings ?line:c.line EquivMapInvalid
            (List.map (fun c -> c.id) lacking)
            "field %s (%s) of the %s spec has no value in %s: no field of that name and type is \
             held in the state mapped from, so set it (and set f = ...)"
            f (string_of_ty ty) what
            (String.concat ", "
               (List.map (fun c -> Printf.sprintf "%s (%s -> %s)" c.id c.source c.target) lacking)))
    (fields_of into)

let resolve ?(old_imports = []) ?(new_imports = []) ~(old_spec : spec) ~(new_spec : spec)
    (file : E.t option) : t * Finding.finding list =
  let findings = ref [] in
  let items = match file with Some f -> f.items | None -> [] in
  report_item_problems findings ~old_spec ~new_spec ~file ~items;
  let forward_side = { from = old_spec; into = new_spec; from_imports = old_imports }
  and reverse_side = { from = new_spec; into = old_spec; from_imports = new_imports } in
  let { forward_written; reverse_written; globals; dropped } =
    collect_items findings ~old_spec ~forward_side items
  in
  report_repeated_globals findings items globals;
  let forward_checked = List.map (check_clause findings ~old_spec forward_side) forward_written
  and reverse_checked = List.map (check_clause findings ~old_spec reverse_side) reverse_written in
  let forward =
    forward_clauses findings ~old_spec ~new_spec ~forward_side ~dropped ~globals forward_checked
  in
  let reverse =
    reverse_clauses findings ~old_spec ~new_spec ~reverse_side ~forward reverse_checked
  in
  report_missing_values findings "new" new_spec forward;
  report_missing_values findings "old" old_spec reverse;
  let map =
    {
      forward;
      reverse;
      touched =
        distinct
          (List.map fst globals @ dropped
          @ List.concat_map
              (fun (_, _, sets) -> List.map fst sets)
              (forward_checked @ reverse_checked));
    }
  in
  if (not (renames_no_state map)) && (has_state_values old_spec || has_state_values new_spec) then
    report findings EquivMapInvalid []
      "the map renames or merges states, and the specs hold state-typed values (a field, param or \
       configuration value of type State), which equiv cannot map yet: keep every state's name";
  (map, List.rev !findings)
