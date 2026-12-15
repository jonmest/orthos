(* Resolution of a migration file against the old and new spec: implicit
   identities, the value of every new field in every clause, and the
   static findings *)

open Ast
module M = Migration_ast

type source = Carried | Computed of expr | Host of expr | Empty | Unset

type clause = {
  id : string;
  implicit : bool;
  source : string;
  guard : expr option;
  target : string;
  fields : (string * source) list;
  line : int option;
}

type config_change = {
  change_id : string;
  config : string;
  before : expr;
  after : expr;
  change_line : int;
}

type t = {
  name : string;
  old_spec : spec;
  new_spec : spec;
  clauses : clause list;
  dropped : string list;
  config_changes : config_change list;
}

let implicit_id state = "MIG-=" ^ state
let clauses_of plan state = List.filter (fun c -> c.source = state) plan.clauses

let host_values plan =
  List.concat_map
    (fun c ->
      List.filter_map
        (fun (field, source) ->
          match source with
          | Host p -> Some (c, field, p)
          | Carried | Computed _ | Empty | Unset -> None)
        c.fields)
    plan.clauses

(* Names appearing more than once, in first-occurrence order *)
let duplicates names =
  let rec go seen dups = function
    | [] -> List.rev dups
    | n :: rest ->
        if List.mem n seen && not (List.mem n dups) then go seen (n :: dups) rest
        else go (n :: seen) dups rest
  in
  go [] [] names

(* The parser reads [E::V] as a sub-machine state; expressions of the
   migration are over the old spec, so its enums resolve them *)
let resolve_enums (old_spec : spec) =
  map_expr (function
    | QualState (name, value) when Option.is_some (find_enum name old_spec) -> EnumLit (name, value)
    | ( Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
      | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
        e)

(* A side of a config change as a predicate over the configuration value:
   an expression that reads it already is one; any other is its value *)
let as_predicate config e = if List.mem config (expr_vars [] e) then e else BinOp (Eq, Var config, e)

let resolve_value old_spec = function
  | M.Value e -> M.Value (resolve_enums old_spec e)
  | M.Host p -> M.Host (resolve_enums old_spec p)

(* What the checks of one migration share: the two versions, and where findings go *)
type ctx = {
  old_spec : spec;
  new_spec : spec;
  old_imports : (string * spec) list;
  old_fields : (string * ty) list;
  new_fields : (string * ty) list;
  findings : Finding.finding list ref;
}

let report ctx ?(severity = Finding.Error) ?line kind ids fmt =
  Printf.ksprintf
    (fun message -> ctx.findings := Finding.make ?line severity kind ids message :: !(ctx.findings))
    fmt

let add_findings ctx found = ctx.findings := List.rev_append found !(ctx.findings)
let fields_of (spec : spec) = List.filter (fun (f, _) -> f <> state_field) spec.fields

let resolve_item ~old_spec ~new_spec (item : M.item) =
  let kind =
    match item.kind with
    | M.Clause c ->
        M.Clause
          {
            c with
            guard = Option.map (resolve_enums old_spec) c.guard;
            sets =
              List.map
                (fun (a : M.assignment) -> { a with value = resolve_value old_spec a.value })
                c.sets;
          }
    | M.Global_set sets ->
        M.Global_set
          (List.map
             (fun (a : M.assignment) -> { a with value = resolve_value old_spec a.value })
             sets)
    | M.Drop _ as d -> d
    | M.Config_change c ->
        M.Config_change
          {
            c with
            before = resolve_enums old_spec c.before;
            after = resolve_enums new_spec c.after;
          }
  in
  { item with kind }

let check_versions ctx (m : M.t) =
  List.iter
    (fun (spec : spec) ->
      if spec.domain <> m.name then
        report ctx MigrationVersionMismatch [] "the migration is for %s, but %s declares domain %s"
          m.name
          (if spec == ctx.old_spec then "the old spec" else "the new spec")
          spec.domain)
    [ ctx.old_spec; ctx.new_spec ];
  (* A change of configuration alone migrates entities to the same spec *)
  let changes_config =
    List.exists
      (fun (i : M.item) ->
        match i.kind with
        | M.Config_change _ -> true
        | M.Clause _ | M.Global_set _ | M.Drop _ -> false)
      m.items
  in
  let same_spec () = Spec_hash.hash ctx.old_spec = Spec_hash.hash ctx.new_spec in
  if
    ctx.new_spec.version < ctx.old_spec.version
    || (ctx.new_spec.version = ctx.old_spec.version && not (changes_config && same_spec ()))
  then
    report ctx MigrationVersionMismatch []
      "the new spec is version %d, which is not newer than the old spec's version %d: bump \
       `version N` in the new spec%s"
      ctx.new_spec.version ctx.old_spec.version
      (if changes_config then
         " (a migration that only changes configuration names the same spec twice)"
       else "")

let report_duplicate_ids ctx items =
  List.iter
    (fun id ->
      let lines =
        List.filter_map (fun (i : M.item) -> if i.id = id then Some i.line else None) items
      in
      report ctx ~line:(List.nth lines 1) DuplicateRuleId [ id ] "rule ID %s is used %d times" id
        (List.length lines))
    (duplicates (List.map (fun (i : M.item) -> i.id) items))

(* An expression of a clause is evaluated in its source state, whose
   payload it may read *)
let check_expr ctx ~ids ~line ?params ?state ?convert ~what ~expected e =
  add_findings ctx
    (Typecheck.check_expr ~imported_specs:ctx.old_imports ?params ?state ?convert ctx.old_spec ~ids
       ~line ~what ~expected e)

(* The type a [set] must have, when the field can be set *)
let settable ctx ~id ~line field =
  if field = state_field then (
    report ctx ~line InvalidUpdate [ id ] "%s cannot be set; it is the target state of the clause"
      field;
    None)
  else
    match List.assoc_opt field ctx.new_fields with
    | None ->
        report ctx ~line UnknownName [ id ] "the new spec has no field %s%s" field
          (Typecheck.suggest field (List.map fst ctx.new_fields));
        None
    | Some ty -> Some ty

(* An enum the old spec declares otherwise has no values the old fields
   can compute *)
let rec foreign_enum ctx = function
  | TEnum e when not (enum_alike ctx.old_spec ctx.new_spec e) -> Some e
  | TSet t -> foreign_enum ctx t
  | TMap (k, v) -> ( match foreign_enum ctx k with Some e -> Some e | None -> foreign_enum ctx v)
  | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ -> None

let check_assignments ctx ?state ~id ~line (sets : M.assignment list) =
  List.iter
    (fun f -> report ctx ~line InvalidUpdate [ id ] "field %s is set more than once" f)
    (duplicates (List.map (fun (a : M.assignment) -> a.field) sets));
  List.iter
    (fun (a : M.assignment) ->
      match settable ctx ~id ~line a.field with
      | None -> ()
      | Some ty -> (
          match a.value with
          | M.Value e -> (
              match foreign_enum ctx ty with
              | Some enum ->
                  report ctx ~line TypeMismatch [ id ]
                    "field %s is %s, but enum %s is not declared alike in the old spec, so no \
                     expression over the old fields has its values; use host ensures"
                    a.field (string_of_ty ty) enum
              | None ->
                  (* A stored value is converted to the new type: M3
                     proves it fits a range *)
                  check_expr ctx ~ids:[ id ] ~line ?state ~convert:true ~what:("field " ^ a.field)
                    ~expected:ty e)
          | M.Host p ->
              check_expr ctx ~ids:[ id ] ~line ?state
                ~params:[ (a.field, ty) ]
                ~what:("the host ensures predicate of " ^ a.field)
                ~expected:TBool p))
    sets

(* The global sets, each with the item it is written in *)
let collect_globals ctx items =
  let globals =
    List.concat_map
      (fun (item : M.item) ->
        match item.kind with
        | M.Global_set sets ->
            check_assignments ctx ~id:item.id ~line:item.line sets;
            List.map (fun (a : M.assignment) -> (a, item)) sets
        | M.Clause _ | M.Drop _ | M.Config_change _ -> [])
      items
  in
  List.iter
    (fun f ->
      let item = snd (List.find (fun ((a : M.assignment), _) -> a.field = f) (List.rev globals)) in
      report ctx ~line:item.M.line InvalidUpdate [ item.M.id ]
        "field %s is set by more than one global set" f)
    (duplicates (List.map (fun ((a : M.assignment), _) -> a.field) globals));
  globals

(* The fields the migration drops, once each *)
let collect_dropped ctx items =
  let drops =
    List.concat_map
      (fun (item : M.item) ->
        match item.kind with
        | M.Drop fields -> List.map (fun f -> (f, item)) fields
        | M.Clause _ | M.Global_set _ | M.Config_change _ -> [])
      items
  in
  List.iter
    (fun (f, (item : M.item)) ->
      if not (List.mem_assoc f ctx.old_fields) then
        report ctx ~line:item.line UnknownName [ item.id ] "the old spec has no field %s%s" f
          (Typecheck.suggest f (List.map fst ctx.old_fields)))
    drops;
  List.iter
    (fun f ->
      let item = snd (List.find (fun (g, _) -> g = f) (List.rev drops)) in
      report ctx ~line:item.M.line DuplicateDeclaration [ item.M.id ] "field %s is dropped twice" f)
    (duplicates (List.map fst drops));
  List.fold_left (fun acc (f, _) -> if List.mem f acc then acc else acc @ [ f ]) [] drops

(* A field both declare with the same representation, and not dropped,
   is carried over: a change of named type or range keeps the stored
   value, which M3 checks against the new range *)
let carried ctx ~dropped f =
  (not (List.mem f dropped))
  &&
  match (List.assoc_opt f ctx.old_fields, List.assoc_opt f ctx.new_fields) with
  | Some a, Some b -> same_representation ctx.old_spec ctx.new_spec a b
  | Some _, None | None, Some _ | None, None -> false

let report_undropped_fields ctx ~dropped =
  List.iter
    (fun (f, ty) ->
      if (not (List.mem f dropped)) && not (carried ctx ~dropped f) then
        match List.assoc_opt f ctx.new_fields with
        | None ->
            report ctx MigrationUndroppedField []
              "field %s of the old spec is not in the new spec: drop it explicitly (drop field %s)"
              f f
        | Some new_ty ->
            report ctx MigrationUndroppedField []
              "field %s is %s in the old spec and %s in the new one: drop it explicitly and set \
               the new value"
              f (string_of_ty ty) (string_of_ty new_ty))
    ctx.old_fields

(* The explicit clauses, checked: their states exist, their guards and sets check *)
let check_explicit_clauses ctx items =
  let { old_spec; new_spec; new_fields; _ } = ctx in
  List.filter_map
    (fun (item : M.item) ->
      match item.kind with
      | M.Clause { source; guard; target; sets } ->
          let line = item.line and id = item.id in
          if not (List.mem source old_spec.states) then
            report ctx ~line UnknownName [ id ] "the old spec has no state %s%s" source
              (Typecheck.suggest source old_spec.states);
          if not (List.mem target new_spec.states) then
            report ctx ~line UnknownName [ id ] "the new spec has no state %s%s" target
              (Typecheck.suggest target new_spec.states);
          let state = if List.mem source old_spec.states then Some source else None in
          Option.iter
            (check_expr ctx ~ids:[ id ] ~line ?state ~what:"the guard" ~expected:TBool)
            guard;
          (* A payload field is set only where the target holds it *)
          List.iter
            (fun (a : M.assignment) ->
              if
                List.mem target new_spec.states && List.mem_assoc a.field new_fields
                && not (field_exists_in new_spec ~state:target a.field)
              then
                report ctx ~line FieldOutOfState [ id ] "field %s exists only in %s, not in %s"
                  a.field
                  (String.concat ", " (field_states new_spec a.field))
                  target)
            sets;
          check_assignments ctx ?state ~id ~line sets;
          Some (item, source, guard, target, sets)
      | M.Global_set _ | M.Drop _ | M.Config_change _ -> None)
    items

(* The fields of the target state: a payload field is carried only from
   a source state that holds it *)
let fields_for ctx ~dropped ~globals ~source ~target (sets : M.assignment list) =
  let carried f = carried ctx ~dropped f && field_exists_in ctx.old_spec ~state:source f in
  List.filter_map
    (fun ((f, _) as field) ->
      if field_exists_in ctx.new_spec ~state:target f then Some field else None)
    ctx.new_fields
  |> List.map (fun (f, ty) ->
      let set_here = List.find_opt (fun (a : M.assignment) -> a.field = f) sets in
      let set_globally =
        List.find_map (fun ((a : M.assignment), _) -> if a.field = f then Some a else None) globals
      in
      let source =
        match (set_here, set_globally) with
        | Some a, (Some _ | None) | None, Some a -> (
            match a.value with M.Value e -> Computed e | M.Host p -> Host p)
        | None, None -> if carried f then Carried else if starts_empty ty then Empty else Unset
      in
      (f, source))

(* One clause per explicit clause of each old state; a state without one maps to the new
   state of the same name, if there is one *)
let build_clauses ctx ~dropped ~globals explicit =
  List.concat_map
    (fun state ->
      match List.filter (fun (_, source, _, _, _) -> source = state) explicit with
      | [] ->
          if List.mem state ctx.new_spec.states then
            [
              {
                id = implicit_id state;
                implicit = true;
                source = state;
                guard = None;
                target = state;
                fields = fields_for ctx ~dropped ~globals ~source:state ~target:state [];
                line = None;
              };
            ]
          else []
      | mine ->
          List.map
            (fun ((item : M.item), source, guard, target, sets) ->
              {
                id = item.id;
                implicit = false;
                source;
                guard;
                target;
                fields = fields_for ctx ~dropped ~globals ~source ~target sets;
                line = Some item.line;
              })
            mine)
    ctx.old_spec.states

let report_missing_fields ctx clauses =
  List.iter
    (fun (f, ty) ->
      let lacking =
        List.filter
          (fun c ->
            match List.assoc_opt f c.fields with
            | Some Unset -> true
            | Some (Carried | Computed _ | Host _ | Empty) | None -> false)
          clauses
      in
      if lacking <> [] then
        report ctx MigrationMissingField
          (List.map (fun c -> c.id) lacking)
          "field %s (%s) %s, and %s: set it there, or once with a global set" f (string_of_ty ty)
          (if List.mem_assoc f ctx.old_fields then "has no value in the source state" else "is new")
          (if List.length lacking = 1 then "this clause does not set it"
           else Printf.sprintf "these %d clauses do not set it" (List.length lacking)))
    ctx.new_fields

let report_resurrected_terminals ctx clauses =
  List.iter
    (fun c ->
      if
        List.mem c.source (terminal_states ctx.old_spec)
        && List.mem c.target ctx.new_spec.states
        && not (List.mem c.target (terminal_states ctx.new_spec))
      then
        report ctx ?line:c.line MigrationResurrectsTerminal [ c.id ]
          "%s maps entities in %s, which is terminal in the old spec, to %s, which is not terminal \
           in the new one"
          c.id c.source c.target)
    clauses

(* One side of a config change, as a predicate over the configuration value *)
let check_config_side ctx ~id ~line ~config (spec : spec) what e =
  let p = as_predicate config e in
  (* It says which values the deployment uses: no field, no
     param, only the value and constants *)
  List.iter
    (fun v ->
      if v <> config && Option.is_none (find_const v spec) then
        report ctx ~line UnknownName [ id ]
          "the %s value of %s reads %s: a config change reads only %s and constants" what config v
          config)
    (expr_vars [] p);
  add_findings ctx
    (Typecheck.check_expr spec ~ids:[ id ] ~line
       ~what:(Printf.sprintf "the %s value of %s" what config)
       ~expected:TBool p);
  p

let collect_config_changes ctx items =
  let { old_spec; new_spec; _ } = ctx in
  let config_changes =
    List.filter_map
      (fun (item : M.item) ->
        match item.kind with
        | M.Config_change { config; before; after } -> (
            let id = item.id and line = item.line in
            match (find_config config old_spec, find_config config new_spec) with
            | None, _ | _, None ->
                let declared =
                  List.map (fun c -> c.config_name) (old_spec.configs @ new_spec.configs)
                in
                report ctx ~line UnknownName [ id ]
                  "%s is not a configuration value of both specs%s" config
                  (Typecheck.suggest config declared);
                None
            | Some o, Some n when not (same_ty old_spec new_spec o.config_ty n.config_ty) ->
                report ctx ~line TypeMismatch [ id ]
                  "configuration value %s is %s in the old spec and %s in the new one" config
                  (string_of_ty o.config_ty) (string_of_ty n.config_ty);
                None
            | Some _, Some _ ->
                let before = check_config_side ctx ~id ~line ~config old_spec "old" before
                and after = check_config_side ctx ~id ~line ~config new_spec "new" after in
                Some { change_id = id; config; before; after; change_line = line })
        | M.Clause _ | M.Global_set _ | M.Drop _ -> None)
      items
  in
  List.iter
    (fun c ->
      let change = List.find (fun x -> x.config = c) (List.rev config_changes) in
      report ctx ~line:change.change_line DuplicateDeclaration [ change.change_id ]
        "configuration value %s changes more than once" c)
    (duplicates (List.map (fun c -> c.config) config_changes));
  config_changes

let resolve ?(old_imports = []) ~(old_spec : spec) ~(new_spec : spec) (m : M.t) :
    t * Finding.finding list =
  let findings = ref [] in
  let ctx =
    {
      old_spec;
      new_spec;
      old_imports;
      old_fields = fields_of old_spec;
      new_fields = fields_of new_spec;
      findings;
    }
  in
  let items = List.map (resolve_item ~old_spec ~new_spec) m.items in
  check_versions ctx m;
  report_duplicate_ids ctx items;
  let globals = collect_globals ctx items in
  let dropped = collect_dropped ctx items in
  report_undropped_fields ctx ~dropped;
  let explicit = check_explicit_clauses ctx items in
  let clauses = build_clauses ctx ~dropped ~globals explicit in
  report_missing_fields ctx clauses;
  report_resurrected_terminals ctx clauses;
  let config_changes = collect_config_changes ctx items in
  ({ name = m.name; old_spec; new_spec; clauses; dropped; config_changes }, List.rev !findings)
