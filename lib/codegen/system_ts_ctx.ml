open Ears.System_ast

(* What a system's TypeScript is generated from, and the names it declares *)
type t = { loaded : System.Load.t; mode : Ts_syntax.mode }

let system c = c.loaded.system
let world_ty c = (system c).name ^ "World"
let event_ty c = (system c).name ^ "Event"
let command_ty c = (system c).name ^ "Command"
let outcome_ty c = (system c).name ^ "Outcome"
let configs_ty c = (system c).name ^ "Configs"
let spec_of c (comp : component) = List.assoc comp.spec_alias c.loaded.members

(* The components whose spec declares configuration values *)
let config_components c =
  List.filter (fun comp -> (spec_of c comp).configs <> []) (system c).components

let has_configs c = config_components c <> []
let context_params c = if has_configs c then [ ("configs", configs_ty c) ] else []

(* The configuration a member's core takes, as its last argument *)
let member_config_arg c (comp : component) =
  if (spec_of c comp).configs = [] then ""
  else ", configs." ^ Ts_syntax.ts_field ~mode:c.mode comp.name
