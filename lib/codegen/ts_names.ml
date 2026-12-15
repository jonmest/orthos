open Ears.Ast
open Model.Ir

let state_type (model : model) = model.domain ^ "State"
let event_type (model : model) = model.domain ^ "Event"
let command_type (model : model) = model.domain ^ "Command"
let handlers_type (model : model) = model.domain ^ "CommandHandlers"
let result_type (model : model) = model.domain ^ "StepResult"
let audit_type (model : model) = model.domain ^ "AuditRecord"
let parse_event_result_type (model : model) = model.domain ^ "ParseEventResult"
let model_status_type (model : model) = model.domain ^ "Status"
let config_type (model : model) = model.domain ^ "Config"
let functions_type (model : model) = model.domain ^ "Functions"
let args_type (f : fn_decl) = Names.upper_camel f.fn_name ^ "Args"
let violation_name (f : fn_decl) = f.fn_name ^ "Violation"
let check_name (f : fn_decl) = "check" ^ Names.upper_camel f.fn_name ^ "Contract"
let samples_name (f : fn_decl) = f.fn_name ^ "Samples"

(* The checked wrapper a call of a pure function goes through *)
let checked_name (f : fn_decl) = "checked" ^ Names.upper_camel f.fn_name

let context_params (model : model) =
  (if has_configs model then [ ("config", config_type model) ] else [])
  @ if has_fns model then [ ("fns", functions_type model) ] else []

let context_param ?(name = Fun.id) model =
  String.concat ""
    (List.map (fun (p, ty) -> Printf.sprintf ", %s: %s" (name p) ty) (context_params model))

let context_arg model = String.concat "" (List.map (fun (p, _) -> ", " ^ p) (context_params model))
