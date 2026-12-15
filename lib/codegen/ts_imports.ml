open Ears.Ast
open Model.Ir
open Ts_names
module L = Layout

type source = { from : string; types : string list; values : string list }

let types_module ~from (model : model) =
  let status (sub : sub_machine) = Ts_syntax.status_type sub.sub_alias in
  let enum (e : enum_decl) = e.enum_name in
  {
    from;
    types =
      [
        state_type model;
        model_status_type model;
        "StateVariant";
        event_type model;
        command_type model;
        handlers_type model;
        result_type model;
        audit_type model;
      ]
      @ List.map status model.sub_machines
      @ List.map enum model.enums
      @ [ config_type model; config_type model ^ "Values"; "ConfigError"; "ConfigureResult" ]
      @ (functions_type model :: List.map args_type model.fns)
      @ [ "ContractViolation"; model.domain ^ "Init"; model.domain ^ "CreateResult" ]
      @ [ "Persisted"; "RestoreError"; "RestoreResult" ]
      @ [ "EventError"; parse_event_result_type model ];
    (* A named type is a type and the value that makes its checked values *)
    values = "SPEC" :: List.map (fun d -> d.type_named.named_name) model.types;
  }

let core_module ~from (model : model) =
  let names_of f = [ checked_name f; check_name f; samples_name f; violation_name f ] in
  { from; types = []; values = [ "step"; "invariantErrors" ] @ List.concat_map names_of model.fns }

let single_file ~from model =
  let types = types_module ~from model and core = core_module ~from model in
  { from; types = types.types; values = core.values @ types.values }

let import ~keyword ~from = function
  | [] -> L.empty
  | [ single ] -> L.linef "%s { %s } from %S;" keyword single from
  | _ :: _ :: _ as names ->
      L.concat
        [
          L.linef "%s {" keyword;
          L.indent ~by:2 (L.concat (List.map (L.linef "%s,") names));
          L.linef "} from %S;" from;
        ]

let importing ~mode sources code =
  let read = List.filter Ts_identifiers.(mem (read_by code)) in
  let imports { from; types; values } =
    L.concat
      [
        import ~keyword:"import type" ~from (read types);
        import ~keyword:"import" ~from (read values);
      ]
  in
  L.concat [ L.concat (List.map imports sources); L.blank; code; Ts_helpers.called_by ~mode code ]
