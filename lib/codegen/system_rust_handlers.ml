open Ears.Ast
open Ears.System_ast
open Rust_syntax

let action_exprs = function
  | Create { key; on; values; then_step; _ } ->
      [ key ] @ Option.to_list on @ List.map snd values
      @ Option.fold ~none:[] ~some:(fun c -> c.args) then_step
  | Step { target = Singleton _; call } -> call.args
  | Step { target = Instance (_, k); call } -> k :: call.args
  | Step_every { on; call; _ } -> Option.to_list on @ call.args

let rule_exprs (r : rule) =
  Option.to_list r.guard
  @
  match r.outcome with
  | Effects acts -> List.concat_map action_exprs acts
  | Reject _ | Ignore _ -> []

(* Whether a rule changes the component, so its next state is [mut] *)
let rule_mutates comp_name (r : rule) =
  match r.outcome with
  | Reject _ | Ignore _ -> false
  | Effects acts ->
      List.exists
        (function
          | Create { pop; _ } -> pop = comp_name
          | Step { target = Singleton n; _ } -> n = comp_name
          | Step { target = Instance (p, _); _ } -> p = comp_name
          | Step_every { pop; _ } -> pop = comp_name)
        acts

let rules_use_configs (ctx : System_rust_ctx.t) rules =
  System_rust_ctx.has_configs ctx
  && List.exists
       (fun (r : rule) ->
         List.exists (fun (c : component) -> rule_mutates c.name r) ctx.config_components)
       rules

let rules_of (ctx : System_rust_ctx.t) (ev : event) =
  List.filter (fun (r : rule) -> r.event = ev.ev_name) ctx.sys.rules

(* The commands a rule's actions emit; a creation without a first step emits none *)
let emits_commands actions =
  List.exists
    (function
      | Create { then_step = None; _ } -> false
      | Create { then_step = Some _; _ } | Step _ | Step_every _ -> true)
    actions

(* What a rule does once its guard holds *)
let effects (scope : System_rust_action.scope) (r : rule) actions =
  let ctx = scope.ctx in
  let commands = emits_commands actions in
  let next_local (c : component) =
    let mut_kw = if rule_mutates c.name r then "mut " else "" in
    Layout.linef "let %snext_%s = world.%s.clone();" mut_kw c.name c.name
  in
  let world_fields =
    List.map (fun (c : component) -> Printf.sprintf "%s: next_%s" c.name c.name) ctx.sys.components
  in
  Layout.concat
    [
      Layout.concat (List.map next_local ctx.sys.components);
      Layout.when_ commands (fun () -> Layout.line "let mut commands = Vec::new();");
      Layout.blank;
      blank_separated (List.mapi (fun idx act -> System_rust_action.layout scope ~idx act) actions);
      Layout.blank;
      brace_lit ~prefix:"let next_world = " ~suffix:";" ctx.world_ty world_fields;
      Layout.linef "return %s::Transitioned { rule: %s, world: next_world, %s };" ctx.outcome_ty
        (string_lit r.id)
        (if commands then "commands" else "commands: Vec::new()");
    ]

let rule ctx ex (r : rule) =
  let guard =
    match r.guard with Some g -> System_rust_expr.emit_expr ex ~bound:[] g | None -> "true"
  in
  let scope multi : System_rust_action.scope = { ctx; ex; rule_id = r.id; multi } in
  let body =
    match r.outcome with
    | Reject reason -> System_rust_action.reject (scope false) (string_lit reason)
    | Ignore reason -> System_rust_action.ignore_ (scope false) reason
    | Effects actions -> effects (scope (List.length actions > 1)) r actions
  in
  Layout.concat
    [
      Layout.linef "// @satisfies(%s)" r.id;
      if_header ~wrapping:Operators guard;
      Layout.indent body;
      Layout.line "}";
    ]

let param_binding used (p : param) =
  let bind = if used p.param_name then p.param_name else "_" ^ p.param_name in
  Printf.sprintf "%s: %s" bind (System_rust_types.param_type p)

(* Handles one event: its rules in order, then the fallthrough *)
let handler (ctx : System_rust_ctx.t) (ev : event) =
  let rules = rules_of ctx ev in
  let ex =
    System_rust_ctx.expr_context ctx
      ~ev_params:(List.map (fun (p : param) -> (p.param_name, p)) ev.ev_params)
  in
  let used p = List.exists (fun r -> List.exists (uses_var p) (rule_exprs r)) rules in
  let params =
    (Printf.sprintf "world: &%s" ctx.world_ty :: List.map (param_binding used) ev.ev_params)
    @ if rules_use_configs ctx rules then [ Printf.sprintf "configs: &%s" ctx.configs_ty ] else []
  in
  let name = System_rust_ctx.handler_name ev.ev_name in
  let flat = Printf.sprintf "fn %s(%s) -> %s {" name (String.concat ", " params) ctx.outcome_ty in
  Layout.concat
    [
      Layout.linef "/// Handles `%s` (%s), in rule order." ev.ev_name
        (String.concat ", " (List.map (fun (r : rule) -> r.id) rules));
      Layout.fit ~flat
        (Layout.concat
           [
             Layout.linef "fn %s(" name;
             Layout.indent (Layout.concat (List.map (fun p -> Layout.line (p ^ ",")) params));
             Layout.linef ") -> %s {" ctx.outcome_ty;
           ]);
      Layout.indent
        (Layout.concat
           [
             blank_separated (List.map (rule ctx ex) rules);
             Layout.when_ (rules <> []) (fun () -> Layout.blank);
             Layout.linef "%s::Unhandled { world: world.clone() }" ctx.outcome_ty;
           ]);
      Layout.line "}";
      Layout.blank;
    ]

(* The router: one arm per event, calling its handler *)
let step (ctx : System_rust_ctx.t) =
  let events = ctx.sys.events in
  let any_uses_configs = List.exists (fun ev -> rules_use_configs ctx (rules_of ctx ev)) events in
  let config_param =
    if System_rust_ctx.has_configs ctx then
      Printf.sprintf ", %s: &%s" (if any_uses_configs then "configs" else "_configs") ctx.configs_ty
    else ""
  in
  let arm (ev : event) =
    let params = List.map (fun (p : param) -> p.param_name) ev.ev_params in
    let pattern =
      match params with
      | [] -> Printf.sprintf "%s::%s" ctx.event_ty ev.ev_name
      | ps -> Printf.sprintf "%s::%s { %s }" ctx.event_ty ev.ev_name (String.concat ", " ps)
    in
    let args =
      ("world" :: params) @ if rules_use_configs ctx (rules_of ctx ev) then [ "configs" ] else []
    in
    let call =
      Printf.sprintf "%s(%s)" (System_rust_ctx.handler_name ev.ev_name) (String.concat ", " args)
    in
    (* An event whose per-member param misses a member's value is refused before any rule runs *)
    let checks =
      List.map
        (fun (param, pop) ->
          braces
            (Printf.sprintf "if let Some(key) = world.%s.keys().find(|k| !%s.contains_key(*k)) {"
               pop param)
            (Layout.linef
               "return %s::Invalid { reason: format!(\"%s has no value for %s[{:?}]\", key), \
                world: world.clone() };"
               ctx.outcome_ty param pop))
        (per_params ev)
    in
    match checks with
    | [] ->
        Layout.fit
          ~flat:(Printf.sprintf "%s => %s," pattern call)
          (braces (Printf.sprintf "%s => {" pattern) (Layout.line call))
    | checks ->
        braces (Printf.sprintf "%s => {" pattern) (Layout.concat (checks @ [ Layout.line call ]))
  in
  Layout.concat
    [
      Layout.line "/// Applies one system event atomically across all affected components.";
      Layout.linef "pub fn step(%s: &%s, event: %s%s) -> %s {"
        (if events = [] then "_world" else "world")
        ctx.world_ty ctx.event_ty config_param ctx.outcome_ty;
      Layout.indent
        (if events = [] then Layout.line "match event {}"
         else braces "match event {" (Layout.concat (List.map arm events)));
      Layout.line "}";
    ]

let layout ctx =
  Layout.concat [ Layout.concat (List.map (handler ctx) ctx.System_rust_ctx.sys.events); step ctx ]
