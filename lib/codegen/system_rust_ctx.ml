open Ears.System_ast

type t = {
  sys : Ears.System_ast.t;
  loaded : System.Load.t;
  world_ty : string;
  event_ty : string;
  cmd_ty : string;
  outcome_ty : string;
  configs_ty : string;
  config_components : component list;
  helpers : Rust_operators.Helper.t list ref;
}

let of_loaded (loaded : System.Load.t) =
  let sys = loaded.system in
  {
    sys;
    loaded;
    world_ty = sys.name ^ "World";
    event_ty = sys.name ^ "Event";
    cmd_ty = sys.name ^ "Command";
    outcome_ty = sys.name ^ "Outcome";
    configs_ty = sys.name ^ "Configs";
    config_components =
      List.filter
        (fun (c : component) -> (List.assoc c.spec_alias loaded.members).configs <> [])
        sys.components;
    helpers = ref [];
  }

let has_configs t = t.config_components <> []

(* The spec a component runs, and the module of its generated core *)
let member t (c : component) =
  (List.assoc c.spec_alias t.loaded.members, System_rust_member.member_mod ~sys:t.sys c.spec_alias)

(* The argument that passes a member its configuration, if its spec has one *)
let member_config_arg (c : component) (sp : Ears.Ast.spec) =
  if sp.configs = [] then "" else Printf.sprintf ", &configs.%s" c.name

let handler_name ev_name = "handle_" ^ Names.snake_case ev_name

let expr_context t ~ev_params : System_rust_expr.context =
  { sys = t.sys; loaded = t.loaded; ev_params; helpers = t.helpers }
