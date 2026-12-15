open Ears.Ast
open Model.Ir
open Rust_syntax
open Rust_payload
open Rust_fns

let state_struct (model : model) = model.domain ^ "State"

(* The error vocabulary of [create] and [restore] (PERSIST-01 section 4) *)
let error_type ~has_migrations (model : model) =
  Layout.concat
    [
      docs
        [
          "Why `create` or `restore` refuses a state. `field` is a path in the";
          "persisted record, such as `state.status`; `rule` is the ID of a";
          Printf.sprintf "violated invariant, or `%s` for the initial declaration." initial_id;
        ];
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces "pub enum RestoreError {"
        (Layout.concat
           ([
              Layout.line "UnknownVersion { version: i64 },";
              Layout.line "HashMismatch { version: i64, hash: String },";
              Layout.line "UnknownState { tag: String },";
              Layout.line "BadField { field: String, expected: &'static str },";
              Layout.line "MissingField { field: String },";
              Layout.line "Invariant { rule: &'static str },";
            ]
           @ (if has_migrations then
                [ Layout.line "HostContract { field: &'static str, clause: &'static str }," ]
              else [])
           @
           if has_fns model then [ Layout.line "Contract { violation: ContractViolation }," ]
           else []));
      Layout.blank;
    ]

let invariant_check ~(model : model) inv =
  let not_holds = Rust_expr.emit_expr ~model ~params:[] (Not inv.inv_predicate) in
  let cond =
    match inv.inv_state with
    | None -> not_holds
    | Some s -> Printf.sprintf "%s == Status::%s && %s" (status_of ~model "state") s not_holds
  in
  Layout.concat
    [
      if_header cond;
      Layout.indent
        (Layout.linef "errors.push(RestoreError::Invariant { rule: %s });"
           (string_lit inv.inv_rule_id));
      Layout.line "}";
    ]

(* The check of the invariants that apply in a state, in rule order *)
let invariant_errors (model : model) =
  let signature ~state_param ~context =
    Printf.sprintf "fn invariant_errors(%s: &%s%s) -> Vec<RestoreError> {" state_param
      (state_struct model) context
  in
  let body =
    match model.invariants with
    | [] ->
        braces
          (signature ~state_param:"_state"
             ~context:(context_param ~model ~reads:false ~calls:false))
          (Layout.line "Vec::new()")
    | invariants ->
        let calls = invariants_call_fns model in
        braces
          (signature ~state_param:"state"
             ~context:(context_param ~model ~reads:(invariants_read_configs model) ~calls))
          (Layout.concat
             [
               Layout.when_ calls (fun () ->
                   Layout.concat
                     [
                       Layout.line "let checked = Checked::new(fns);";
                       Layout.line "let fns = &checked;";
                     ]);
               Layout.line "let mut errors = Vec::new();";
               Layout.blank;
               Layout.concat (List.map (invariant_check ~model) invariants);
               Layout.blank;
               (if calls then
                  braces "match checked.violation() {"
                    (Layout.concat
                       [
                         Layout.line
                           "Some(violation) => vec![RestoreError::Contract { violation }],";
                         Layout.line "None => errors,";
                       ])
                else Layout.line "errors");
             ])
  in
  Layout.concat [ docs [ "The invariants the state violates, in rule order." ]; body; Layout.blank ]

let errors_layout ~has_migrations (model : model) =
  Layout.concat [ error_type ~has_migrations model; invariant_errors model ]

let init_declaration (model : model) (initial : initial) =
  Layout.concat
    [
      docs
        [
          Printf.sprintf "The field values a new %s is created with. Its status starts at"
            model.entity_name;
          Printf.sprintf "`%s`; Set and Map fields start empty%s." initial.init_state
            (if model.enums = [] then "" else ", except maps keyed by an enum");
        ];
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces
        (Printf.sprintf "pub struct %sInit {" model.domain)
        (Layout.concat
           (List.map
              (fun (f, ty) -> Layout.linef "pub %s: %s," f (rust_ty ty))
              (initial_inputs model)));
      Layout.blank;
    ]

let initial_state_literal (model : model) (initial : initial) =
  let field (f, ty) =
    if f <> model.state_field && not (is_payload_field model f) then
      [
        Layout.linef "%s: %s," f
          (match ty with
          | TSet _ -> "Vec::new()"
          | TMap _ when starts_empty ty -> "std::collections::BTreeMap::new()"
          | TMap _ | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ -> "init." ^ f);
      ]
    else []
  in
  let status =
    if has_payloads model then
      Layout.linef "payload: %s,"
        (payload_variant ~prefix:"" ~model initial.init_state
           (List.map (fun (f, _) -> (f, "init." ^ f)) (payload_of model initial.init_state)))
    else Layout.linef "status: Status::%s," initial.init_state
  in
  braces ~footer:"};"
    (Printf.sprintf "let state = %s {" (state_struct model))
    (Layout.concat (status :: List.concat_map field model.fields))

(* The initial declaration's check, then the invariants of its state. A call the predicate makes
   that breaks a contract is the error. *)
let initial_check (model : model) = function
  | None ->
      Layout.concat
        [
          Layout.linef "let errors = invariant_errors(&state%s);" (context_arg model); Layout.blank;
        ]
  | Some predicate ->
      let invariant_error =
        Layout.linef "errors.push(RestoreError::Invariant { rule: %s });" (string_lit initial_id)
      in
      let fails =
        if calls_fns model [ predicate ] then
          Layout.concat
            [
              braces ~footer:"};" "let holds = {"
                (Layout.concat
                   [
                     Layout.line "let fns = &checked;";
                     Layout.text (Rust_expr.emit_expr ~model ~params:[] predicate);
                   ]);
              braces "if let Some(violation) = checked.violation() {"
                (Layout.line "return Err(vec![RestoreError::Contract { violation }]);");
              braces "if !holds {" invariant_error;
            ]
        else
          Layout.concat
            [
              if_header (Rust_expr.emit_expr ~model ~params:[] (Not predicate));
              Layout.indent invariant_error;
              Layout.line "}";
            ]
      in
      Layout.concat
        [
          Layout.line "let mut errors = Vec::new();";
          Layout.when_ (calls_fns model [ predicate ]) (fun () ->
              Layout.line "let checked = Checked::new(fns);");
          fails;
          Layout.linef "errors.extend(invariant_errors(&state%s));" (context_arg model);
          Layout.blank;
        ]

(* [create]: the initial state from explicit field values, validated against the initial
   declaration and the invariants of its state *)
let create_function (model : model) (initial : initial) =
  let inputs = initial_inputs model in
  Layout.concat
    [
      docs
        [
          "The initial state with the given field values, or an `Invariant`";
          Printf.sprintf "error for each condition they violate: `%S` for the initial" initial_id;
          Printf.sprintf "declaration, or an invariant that applies in `%s`." initial.init_state;
        ];
      braces
        (Printf.sprintf "pub fn create(%s: %sInit%s) -> Result<%s, Vec<RestoreError>> {"
           (if inputs = [] then "_init" else "init")
           model.domain
           (context_param ~model ~reads:true ~calls:true)
           (state_struct model))
        (Layout.concat
           [
             initial_state_literal model initial;
             Layout.blank;
             initial_check model initial.init_where;
             if_else "errors.is_empty()" (Layout.line "Ok(state)") (Layout.line "Err(errors)");
           ]);
      Layout.blank;
    ]

let create_layout (model : model) initial =
  Layout.concat [ init_declaration model initial; create_function model initial ]
