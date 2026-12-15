open Ears.Ast
open Ears.System_ast
open Ts_syntax
module L = Layout
module C = System_ts_ctx

(* A system event is handled by trying its rules in order; each rule's effects
   step members of the world, atomically: the first refusal returns *)

let next_var name = "next" ^ Names.upper_camel name

let refusal outcome rule_id reason_expr =
  object_lit ~prefix:"return " ~suffix:";"
    [
      Printf.sprintf "outcome: %s" (string_lit outcome);
      Printf.sprintf "rule: %s" (string_lit rule_id);
      Printf.sprintf "reason: %s" reason_expr;
      "world";
    ]

(* What a rule does with the outcome of stepping a member: its commands are
   collected, its refusal is the rule's *)
let step_check ~rule_id ~res_var ~on_state_update ~comp_name ~key =
  let key_prop =
    match key with
    | Some key_v -> if key_v = "key" then "key, " else "key: " ^ key_v ^ ", "
    | None -> ""
  in
  L.concat
    [
      L.linef "if (%s.outcome === \"transitioned\") {" res_var;
      L.indent ~by:2
        (L.concat
           [
             L.linef "%s;" on_state_update;
             L.linef "for (const cmd of %s.commands) {" res_var;
             L.linef "  commands.push({ component: %s, %scommand: cmd });" (string_lit comp_name)
               key_prop;
             L.line "}";
           ]);
      L.linef "} else if (%s.outcome === \"rejected\") {" res_var;
      L.indent ~by:2 (refusal "rejected" rule_id (res_var ^ ".reason"));
      L.linef "} else if (%s.outcome === \"unhandled\") {" res_var;
      L.indent ~by:2 (refusal "rejected" rule_id {|"unhandled member event"|});
      L.line "}";
    ]

(* A rule's actions, over the world and the event *)
type rule_context = {
  ctx : C.t;
  rule_id : string;
  emit :
    ?bound_vars:(string * string) list ->
    ?members:(string * string) list ->
    ?member_keys:(string * string) list ->
    expr ->
    string;
}

(* The statement [prefix{ tag, args }suffix] that steps with a member event *)
let call_event rc ~prefix ~suffix ~(spec : spec) ?emit (call : step_call) =
  let emit = match emit with Some f -> f | None -> fun e -> rc.emit e in
  match List.find_opt (fun (s : signature) -> s.sig_name = call.call_event) spec.events with
  | None -> L.line (Printf.sprintf "%s{ tag: %s }%s" prefix (string_lit call.call_event) suffix)
  | Some ev_sig ->
      let fields =
        Printf.sprintf "tag: %s" (string_lit call.call_event)
        :: List.map2
             (fun (pname, _) arg ->
               Printf.sprintf "%s: %s" (ts_field ~mode:rc.ctx.mode pname) (emit arg))
             ev_sig.sig_params call.args
      in
      object_lit ~prefix ~suffix fields

(* [const res = Alias.step(subject, event<config>);] *)
let step_call rc ~res_var ~(comp : component) ~subject ~(spec : spec) ?emit call =
  call_event rc
    ~prefix:(Printf.sprintf "const %s = %s.step(%s, " res_var comp.spec_alias subject)
    ~suffix:(C.member_config_arg rc.ctx comp ^ ");")
    ~spec ?emit call

let numbered ~multi base idx = if multi then Printf.sprintf "%s%d" base (idx + 1) else base

let key_const rc ~var key =
  L.linef "const %s = %s;" var (System_ts_expr.key_expr ~emit:(fun e -> rc.emit e) key)

let component_of rc name = Option.get (find_component (C.system rc.ctx) name)

(* A creation needs the member absent and its parent present, as the
   system proofs assume: it is refused otherwise *)
let creation_refusals rc ~pop ~key ~on =
  let refuse cond reason =
    block (L.linef "if (%s) {" cond) (refusal "rejected" rc.rule_id (string_lit reason))
  in
  let parent =
    match (parent_of (component_of rc pop), on) with
    | Some p, Some k ->
        refuse
          (rc.emit (Not (In (k, Var p.parent_pop))))
          (Printf.sprintf "create %s: its parent in %s does not exist" pop p.parent_pop)
    | Some _, None | None, _ -> L.empty
  in
  L.concat
    [
      refuse (rc.emit (In (key, Var pop))) (Printf.sprintf "create %s: the key is taken" pop);
      parent;
    ]

let create_action rc ~multi idx ~pop ~key ~on ~values ~then_step =
  let comp = component_of rc pop in
  let sp = C.spec_of rc.ctx comp in
  let key_var = numbered ~multi "key" idx
  and cr_var = numbered ~multi "created" idx
  and st_var = numbered ~multi "memberState" idx in
  (* The parent link is not set here: the member's own rule sets it, in
     the step that follows, as the system proofs assume *)
  let init_kv (fname, fty) =
    let value =
      match List.assoc_opt fname values with
      | Some e -> rc.emit e
      | None -> System_ts_expr.default_value ~mode:rc.ctx.mode sp fname fty
    in
    Printf.sprintf "%s: %s" (ts_field ~mode:rc.ctx.mode fname) value
  in
  let step =
    match then_step with
    | None -> L.empty
    | Some call ->
        let res_var = numbered ~multi "result" idx in
        L.concat
          [
            step_call rc ~res_var ~comp ~subject:st_var ~spec:sp call;
            step_check ~rule_id:rc.rule_id ~res_var
              ~on_state_update:(Printf.sprintf "%s = %s.state" st_var res_var)
              ~comp_name:pop ~key:(Some key_var);
          ]
  in
  L.concat
    [
      key_const rc ~var:key_var key;
      creation_refusals rc ~pop ~key ~on;
      object_lit
        ~prefix:(Printf.sprintf "const %s = %s.create(" cr_var comp.spec_alias)
        ~suffix:(C.member_config_arg rc.ctx comp ^ ");")
        (List.map init_kv (creation_inputs sp));
      block (L.linef "if (!%s.ok) {" cr_var)
        (refusal "rejected" rc.rule_id (string_lit ("create " ^ pop ^ " failed")));
      L.linef "let %s = %s.state;" st_var cr_var;
      step;
      L.linef "%s[%s] = %s;" (next_var pop) key_var st_var;
    ]

let step_singleton rc ~multi idx ~name ~call =
  let comp = component_of rc name in
  let res_var = numbered ~multi "result" idx in
  L.concat
    [
      step_call rc ~res_var ~comp ~subject:(next_var name) ~spec:(C.spec_of rc.ctx comp) call;
      step_check ~rule_id:rc.rule_id ~res_var
        ~on_state_update:(Printf.sprintf "%s = %s.state" (next_var name) res_var)
        ~comp_name:name ~key:None;
    ]

let step_instance rc ~multi idx ~pop ~key ~call =
  let comp = component_of rc pop in
  let key_var = numbered ~multi "key" idx and res_var = numbered ~multi "result" idx in
  L.concat
    [
      key_const rc ~var:key_var key;
      step_call rc ~res_var ~comp
        ~subject:(Printf.sprintf "%s[%s]" (next_var pop) key_var)
        ~spec:(C.spec_of rc.ctx comp) call;
      step_check ~rule_id:rc.rule_id ~res_var
        ~on_state_update:(Printf.sprintf "%s[%s] = %s.state" (next_var pop) key_var res_var)
        ~comp_name:pop ~key:(Some key_var);
    ]

let step_every rc ~multi idx ~var ~pop ~on ~call =
  let comp = component_of rc pop in
  let res_var = numbered ~multi "result" idx and entry_key = numbered ~multi "entryKey" idx in
  let emit_loop e =
    rc.emit ~bound_vars:[ (var, var) ] ~members:[ (var, pop) ] ~member_keys:[ (var, entry_key) ] e
  in
  let in_parent =
    match (comp.kind, on) with
    | Many { parent = Some { via; _ }; _ }, Some on_e ->
        L.linef "if (%s.%s !== %s) continue;" var (ts_field ~mode:rc.ctx.mode via)
          (System_ts_expr.key_expr ~emit:(fun e -> rc.emit e) on_e)
    | Many _, _ | One, _ -> L.empty
  in
  L.concat
    [
      block
        (L.linef "for (const [%s, %s] of Object.entries(%s)) {" entry_key var (next_var pop))
        (L.concat
           [
             in_parent;
             step_call rc ~res_var ~comp ~subject:var ~spec:(C.spec_of rc.ctx comp) ~emit:emit_loop
               call;
             step_check ~rule_id:rc.rule_id ~res_var
               ~on_state_update:
                 (Printf.sprintf "%s[%s] = %s.state" (next_var pop) entry_key res_var)
               ~comp_name:pop ~key:(Some entry_key);
           ]);
    ]

let action rc ~multi idx = function
  | Create { pop; key; on; values; then_step } ->
      create_action rc ~multi idx ~pop ~key ~on ~values ~then_step
  | Step { target = Singleton name; call } -> step_singleton rc ~multi idx ~name ~call
  | Step { target = Instance (pop, key); call } -> step_instance rc ~multi idx ~pop ~key ~call
  | Step_every { var; pop; on; call } -> step_every rc ~multi idx ~var ~pop ~on ~call

(* The rule's effects: the world after them, built one action at a time *)
let effects rc actions =
  let sys = C.system rc.ctx in
  let multi = List.length actions > 1 in
  let next_declaration (comp : component) =
    match comp.kind with
    | One ->
        L.linef "let %s = world.%s;" (next_var comp.name) (ts_field ~mode:rc.ctx.mode comp.name)
    | Many _ ->
        L.linef "const %s = { ...world.%s };" (next_var comp.name)
          (ts_field ~mode:rc.ctx.mode comp.name)
  in
  let world_fields =
    List.map
      (fun (comp : component) ->
        Printf.sprintf "%s: %s" (ts_field ~mode:rc.ctx.mode comp.name) (next_var comp.name))
      sys.components
  in
  let separated =
    List.mapi
      (fun i a -> L.concat [ L.when_ (i > 0) (fun () -> L.blank); action rc ~multi i a ])
      actions
  in
  L.concat
    [
      L.concat (List.map next_declaration sys.components);
      L.linef "const commands: %s[] = [];" (C.command_ty rc.ctx);
      L.blank;
      L.concat separated;
      L.blank;
      L.line "return {";
      L.indent ~by:2
        (L.concat
           [
             L.line {|outcome: "transitioned",|};
             L.linef "rule: %s," (string_lit rc.rule_id);
             object_lit ~prefix:"world: " ~suffix:"," world_fields;
             L.line "commands,";
           ]);
      L.line "};";
    ]

let rule (c : C.t) ~ev_params (r : rule) =
  let sys = C.system c in
  let expr_ctx =
    {
      System_ts_expr.sys;
      loaded = c.loaded;
      mode = c.mode;
      ev_params;
      members = [];
      member_keys = [];
    }
  in
  let emit ?(bound_vars = []) ?(members = []) ?(member_keys = []) e =
    System_ts_expr.emit_expr ~member_keys expr_ctx ~bound_vars ~members e
  in
  let rc = { ctx = c; rule_id = r.id; emit } in
  let guard = match r.guard with Some g -> emit g | None -> "true" in
  let body =
    match r.outcome with
    | Reject reason -> refusal "rejected" r.id (string_lit reason)
    | Ignore reason -> refusal "ignored" r.id (string_lit reason)
    | Effects actions -> effects rc actions
  in
  L.concat [ L.linef "// @satisfies(%s)" r.id; block (if_head guard) body ]

let handler (c : C.t) (ev : event) =
  let rules = List.filter (fun (r : rule) -> r.event = ev.ev_name) (C.system c).rules in
  let ev_params = List.map (fun (p : param) -> (p.param_name, p.param_ty)) ev.ev_params in
  Ts_handler.make ~event:ev.ev_name ~event_type:(C.event_ty c)
    ~subject:("world", C.world_ty c)
    ~context:(C.context_params c) ~result:(C.outcome_ty c)
    ~rules:(List.map (fun (r : rule) -> (r.id, rule c ~ev_params r)) rules)
