open Ears.Ast
open Ears.System_ast
open Rust_syntax
open System_rust_member

(* What the actions of one rule share *)
type scope = {
  ctx : System_rust_ctx.t;
  ex : System_rust_expr.context;
  rule_id : string;
  multi : bool;  (** the rule has several actions, so its locals are numbered *)
}

let numbered scope base idx = if scope.multi then Printf.sprintf "%s_%d" base (idx + 1) else base
let emit_e scope ?(bound = []) e = System_rust_expr.emit_expr scope.ex ~bound e
let is_str_ref scope ~bound e = System_rust_expr.is_string_ref_like scope.ex ~bound e

let owned_expr scope ?(bound = []) ty e =
  owned_arg ~ty ~is_str_ref:(is_str_ref scope ~bound e) (emit_e scope ~bound e)

(* A struct literal in the middle of a line, [prefix] before it and [suffix] after it. The literal is
   measured as if it started one level (4 columns) deeper than the line; when it does not fit, its
   fields are two levels in and its closing brace one level in, relative to the line. *)
type spliced = prefix:string -> suffix:string -> Layout.t

let spliced_literal head fields : spliced =
 fun ~prefix ~suffix ->
  let literal = Printf.sprintf "%s { %s }" head (String.concat ", " fields) in
  Layout.fit
    ~measure:(4 + String.length literal)
    ~flat:(prefix ^ literal ^ suffix)
    (Layout.concat
       [
         Layout.line (Printf.sprintf "%s%s {" prefix head);
         Layout.indent ~by:8 (Layout.concat (List.map (fun f -> Layout.line (f ^ ",")) fields));
         Layout.indent ~by:4 (Layout.line ("}" ^ suffix));
       ])

let outcome_literal scope variant rule_id reason_expr =
  brace_lit ~prefix:"return " ~suffix:";"
    (scope.ctx.System_rust_ctx.outcome_ty ^ "::" ^ variant)
    [
      Printf.sprintf "rule: %s" (string_lit rule_id);
      Printf.sprintf "reason: %s" reason_expr;
      "world: world.clone()";
    ]

let reject scope reason_expr = outcome_literal scope "Rejected" scope.rule_id reason_expr
let ignore_ scope reason = outcome_literal scope "Ignored" scope.rule_id (string_lit reason)

(* The event a rule sends a member: a literal of its variant *)
let call_event scope ~mod_name ~(spec : spec) ~bound (call : step_call) =
  let head = Printf.sprintf "%s::%sEvent::%s" mod_name spec.domain call.call_event in
  match List.find_opt (fun (s : signature) -> s.sig_name = call.call_event) spec.events with
  | None | Some { sig_params = []; _ } -> fun ~prefix ~suffix -> Layout.line (prefix ^ head ^ suffix)
  | Some ev_sig ->
      let field (pname, pty) arg =
        Printf.sprintf "%s: %s" pname (owned_expr scope ~bound pty arg)
      in
      spliced_literal head (List.map2 field ev_sig.sig_params call.args)

(* What a member's step did: take its new state and commands, or turn the step into a rejection.
   [step_call] is the call of the member's step, between the prefix and the suffix it is given. *)
let member_step_match scope ~mod_name ~(sp : spec) ~(step_call : spliced) ~on_state ~comp_name ~key
    =
  let mo = Printf.sprintf "%s::%sOutcome" mod_name sp.domain in
  let push =
    match key with
    | Some key_v ->
        Printf.sprintf "commands.push(%s::%s { key: %s.clone(), command: cmd });" scope.ctx.cmd_ty
          (Names.upper_camel comp_name) key_v
    | None ->
        Printf.sprintf "commands.push(%s::%s(cmd));" scope.ctx.cmd_ty (Names.upper_camel comp_name)
  in
  let arm pattern body = braces (Printf.sprintf "%s::%s => {" mo pattern) body in
  Layout.concat
    [
      step_call ~prefix:"match " ~suffix:" {";
      Layout.indent
        (Layout.concat
           [
             arm "Transitioned { state, commands: member_cmds, .. }"
               (Layout.concat
                  [
                    Layout.linef "%s;" on_state;
                    braces "for cmd in member_cmds {" (Layout.line push);
                  ]);
             arm "Rejected { reason, .. }" (reject scope "reason");
             Layout.linef "%s::Ignored { .. } => {}" mo;
             arm "Unhandled { .. }" (reject scope "\"unhandled member event\"");
             Layout.when_ (sp.fns <> []) (fun () ->
                 arm "ContractViolated { .. }" (reject scope "\"member contract violated\""));
           ]);
      Layout.line "}";
    ]

let component scope name = Option.get (find_component scope.ctx.sys name)

let member_of scope (comp : component) =
  ( List.assoc comp.spec_alias scope.ctx.loaded.members,
    member_mod ~sys:scope.ctx.sys comp.spec_alias )

let key_binding scope ~idx key =
  let key_var = numbered scope "key" idx in
  (key_var, Layout.linef "let %s = %s;" key_var (owned_expr scope TString key))

(* The fields a created member starts with: the rule's values, else the creation default. The
   parent link is not set here: the member's own rule sets it, in the step that follows, as the
   system proofs assume. *)
let init_fields scope (sp : spec) ~mod_name ~values =
  List.map
    (fun (fname, fty) ->
      let v =
        match List.assoc_opt fname values with
        | Some e -> owned_expr scope fty e
        | None -> default_rust_val ~mod_name sp fname fty
      in
      Printf.sprintf "%s: %s" fname v)
    (creation_inputs sp)

(* A creation needs the member absent and its parent present, as the
   system proofs assume: it is refused otherwise *)
let creation_refusals scope ~pop ~key ~on =
  let refuse cond reason =
    Layout.concat
      [
        Layout.linef "if %s {" cond;
        Layout.indent (reject scope (string_lit reason));
        Layout.line "}";
      ]
  in
  let parent =
    match (parent_of (component scope pop), on) with
    | Some p, Some k ->
        refuse
          (emit_e scope (Not (In (k, Var p.parent_pop))))
          (Printf.sprintf "create %s: its parent in %s does not exist" pop p.parent_pop)
    | Some _, None | None, _ -> Layout.empty
  in
  Layout.concat
    [
      refuse (emit_e scope (In (key, Var pop))) (Printf.sprintf "create %s: the key is taken" pop);
      parent;
    ]

let create scope ~idx ~pop ~key ~on ~values ~then_step =
  let comp = component scope pop in
  let sp, mn = member_of scope comp in
  let key_var, key_line = key_binding scope ~idx key in
  let st_var = numbered scope "member_state" idx in
  let init_struct = Printf.sprintf "%s::%sInit" mn sp.domain in
  let init_expr = spliced_literal init_struct (init_fields scope sp ~mod_name:mn ~values) in
  let config_arg = System_rust_ctx.member_config_arg comp sp in
  let mut_st = match then_step with Some _ -> "mut " | None -> "" in
  Layout.concat
    [
      key_line;
      creation_refusals scope ~pop ~key ~on;
      Layout.concat
        [
          init_expr
            ~prefix:(Printf.sprintf "let Ok(%s%s) = %s::create(" mut_st st_var mn)
            ~suffix:(config_arg ^ ") else {");
          Layout.indent (reject scope (string_lit ("create " ^ pop ^ " failed")));
          Layout.line "};";
        ];
      (match then_step with
      | None -> Layout.empty
      | Some call ->
          let ev = call_event scope ~mod_name:mn ~spec:sp ~bound:[] call in
          member_step_match scope ~mod_name:mn ~sp
            ~step_call:(fun ~prefix ~suffix ->
              ev
                ~prefix:(Printf.sprintf "%s%s::step(&%s, " prefix mn st_var)
                ~suffix:(config_arg ^ ")" ^ suffix))
            ~on_state:(Printf.sprintf "%s = state" st_var)
            ~comp_name:pop ~key:(Some key_var));
      Layout.linef "next_%s.insert(%s, %s);" pop key_var st_var;
    ]

let singleton_step scope ~name ~call =
  let comp = component scope name in
  let sp, mn = member_of scope comp in
  let ev = call_event scope ~mod_name:mn ~spec:sp ~bound:[] call in
  member_step_match scope ~mod_name:mn ~sp
    ~step_call:(fun ~prefix ~suffix ->
      ev
        ~prefix:(Printf.sprintf "%s%s::step(&next_%s, " prefix mn name)
        ~suffix:(System_rust_ctx.member_config_arg comp sp ^ ")" ^ suffix))
    ~on_state:(Printf.sprintf "next_%s = state" name)
    ~comp_name:name ~key:None

let instance_step scope ~idx ~pop ~key ~call =
  let comp = component scope pop in
  let sp, mn = member_of scope comp in
  let key_var, key_line = key_binding scope ~idx key in
  let ev = call_event scope ~mod_name:mn ~spec:sp ~bound:[] call in
  Layout.concat
    [
      key_line;
      member_step_match scope ~mod_name:mn ~sp
        ~step_call:(fun ~prefix ~suffix ->
          ev
            ~prefix:(Printf.sprintf "%s%s::step(&next_%s[&%s], " prefix mn pop key_var)
            ~suffix:(System_rust_ctx.member_config_arg comp sp ^ ")" ^ suffix))
        ~on_state:(Printf.sprintf "next_%s.insert(%s.clone(), state)" pop key_var)
        ~comp_name:pop ~key:(Some key_var);
    ]

let step_every scope ~idx ~var ~pop ~on ~call =
  let comp = component scope pop in
  let sp, mn = member_of scope comp in
  let entry_key = numbered scope "entry_key" idx in
  let bound =
    [
      ( var,
        System_rust_expr.Member_ref
          { state_expr = var; key_expr = Some entry_key; mod_name = mn; sp } );
    ]
  in
  let ev = call_event scope ~mod_name:mn ~spec:sp ~bound call in
  let parent_filter =
    match (comp.kind, on) with
    | Many { parent = Some { via; _ }; _ }, Some on_e ->
        let on_rs =
          if is_str_ref scope ~bound:[] on_e then emit_e scope on_e
          else emit_e scope on_e ^ ".as_str()"
        in
        braces (Printf.sprintf "if %s.%s() != %s {" var via on_rs) (Layout.line "continue;")
    | (Many _ | One), _ -> Layout.empty
  in
  braces
    (Printf.sprintf "for (%s, %s) in next_%s.iter_mut() {" entry_key var pop)
    (Layout.concat
       [
         parent_filter;
         member_step_match scope ~mod_name:mn ~sp
           ~step_call:(fun ~prefix ~suffix ->
             ev
               ~prefix:(Printf.sprintf "%s%s::step(%s, " prefix mn var)
               ~suffix:(System_rust_ctx.member_config_arg comp sp ^ ")" ^ suffix))
           ~on_state:(Printf.sprintf "*%s = state" var)
           ~comp_name:pop ~key:(Some entry_key);
       ])

let layout scope ~idx = function
  | Create { pop; key; on; values; then_step } -> create scope ~idx ~pop ~key ~on ~values ~then_step
  | Step { target = Singleton name; call } -> singleton_step scope ~name ~call
  | Step { target = Instance (pop, key); call } -> instance_step scope ~idx ~pop ~key ~call
  | Step_every { var; pop; on; call } -> step_every scope ~idx ~var ~pop ~on ~call
