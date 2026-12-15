open Ears.Ast
open Model.Ir
open Ts_syntax
open Ts_names
module L = Layout

let readonly_field ~mode (name, ty) =
  Printf.sprintf "readonly %s: %s" (ts_field ~mode name) (ts_ty ~mode ty)

let string_union values = String.concat " | " (List.map string_lit values)

(* The statuses of the sub-machines and the enums a core declares *)
let value_types ~(model : model) =
  let sub (s : sub_machine) =
    L.concat
      [
        L.linef "/** The status of the %s sub-machine: its value in this core. */" s.sub_alias;
        L.linef "export type %s = %s;" (status_type s.sub_alias) (string_union s.sub_states);
        L.blank;
      ]
  in
  let enum (e : enum_decl) =
    L.concat [ L.linef "export type %s = %s;" e.enum_name (string_union e.enum_values); L.blank ]
  in
  L.concat (List.map sub model.sub_machines @ List.map enum model.enums)

let record_type name fields =
  L.concat
    [
      L.linef "export type %s = {" name;
      L.indent ~by:2 (L.concat (List.map (fun f -> L.line (f ^ ";")) fields));
      L.line "};";
      L.blank;
    ]

(* One status of a state with payloads: its own fields on top of those every
   status holds *)
let payload_variant ~mode ~(model : model) status : variant =
 fun ~suffix ->
  let fields =
    Printf.sprintf "readonly tag: %s" (string_lit status)
    :: List.map (readonly_field ~mode) (payload_of model status)
  in
  let closing = Printf.sprintf " & %sBase)" model.domain in
  object_type ~extra:(String.length closing) ~prefix:"| (" ~suffix:(closing ^ suffix) fields

let payload_state ~mode ~(model : model) =
  L.concat
    [
      L.linef "/** The fields the %s holds, whatever its status. */" model.entity_name;
      L.linef "type %sBase = {" model.domain;
      L.indent ~by:2
        (L.concat
           (L.line "readonly [stateBrand]: true;"
           :: List.map (fun f -> L.line (readonly_field ~mode f ^ ";")) (entity_fields model)));
      L.line "};";
      L.blank;
      L.text
        (Printf.sprintf
           {|/**
 * The %s in one of its statuses. A status may add fields of its own.
 */|}
           model.entity_name);
      union_type (state_type model) (List.map (payload_variant ~mode ~model) model.states);
      L.blank;
      L.line "/** The fields of a state in status `T`. */";
      L.linef
        "export type StateVariant<T extends %s> = Omit<Extract<%s, { readonly tag: T }>, typeof \
         stateBrand>;"
        (model_status_type model) (state_type model);
      L.blank;
    ]

let plain_state ~mode ~(model : model) =
  let non_state_fields = List.filter (fun (name, _) -> name <> model.state_field) model.fields in
  L.concat
    [
      L.linef "/** The %s, which holds the same fields in every status. */" model.entity_name;
      record_type (state_type model)
        ([
           "readonly [stateBrand]: true";
           Printf.sprintf "readonly tag: %s" (model_status_type model);
         ]
        @ List.map (readonly_field ~mode) non_state_fields);
    ]

(* The opaque state brand (GEN-02) is not exported, so only
   create/step/restore/migrate produce valid states *)
let state_types ~mode ~(model : model) =
  L.concat
    [
      L.line "declare const stateBrand: unique symbol;";
      L.blank;
      L.linef "/** The status of the %s: the tag of its state. */" model.entity_name;
      L.linef "export type %s = %s;" (model_status_type model) (string_union model.states);
      L.blank;
      (if has_payloads model then payload_state ~mode ~model else plain_state ~mode ~model);
    ]

let tagged_variant name fields : variant =
 fun ~suffix ->
  object_type ~extra:1 ~prefix:"| " ~suffix
    (Printf.sprintf "readonly tag: %s" (string_lit name) :: fields)

let event_types ~mode ~(model : model) =
  match rules_by_event model.event_rules with
  | [] -> L.concat [ L.linef "export type %s = never;" (event_type model); L.blank ]
  | grouped ->
      let variant (ev_name, rules) =
        tagged_variant ev_name (List.map (readonly_field ~mode) (List.hd rules).params)
      in
      L.concat
        [
          L.linef "/** The events the %s handles. */" model.entity_name;
          union_type (event_type model) (List.map variant grouped);
          L.blank;
        ]

let command_variant ~mode ~(model : model) (cs : command_spec) =
  let fields =
    if cs.cmd_spec_name = "PersistState" && cs.cmd_spec_fields = [] then
      [ Printf.sprintf "readonly state: %s" (state_type model) ]
    else List.map (readonly_field ~mode) cs.cmd_spec_fields
  in
  tagged_variant cs.cmd_spec_name fields

let command_types ~mode ~(model : model) =
  let handlers = handlers_type model in
  match model.commands with
  | [] ->
      L.concat
        [
          L.linef "export type %s = never;" (command_type model);
          L.blank;
          L.linef "export type %s<_R> = Record<never, never>;" handlers;
          L.blank;
        ]
  | commands ->
      let handler (cs : command_spec) =
        L.linef "readonly %s: (cmd: Extract<%s, { readonly tag: %S }>) => R;" cs.cmd_spec_name
          (command_type model) cs.cmd_spec_name
      in
      L.concat
        [
          union_type (command_type model) (List.map (command_variant ~mode ~model) commands);
          L.blank;
          L.line "/** Exhaustive handler map: one required method per command tag. */";
          L.linef "export type %s<R> = {" handlers;
          L.indent ~by:2 (L.concat (List.map handler commands));
          L.line "};";
          L.blank;
        ]

let step_result ~(model : model) =
  let state = state_type model in
  let outcome name = Printf.sprintf "readonly outcome: %s" (string_lit name) in
  let unhandled =
    variant (Printf.sprintf "{ %s; readonly state: %s }" (outcome "unhandled") state)
  in
  let contract_violated =
    variant
      (Printf.sprintf "{ %s; readonly violation: ContractViolation; readonly state: %s }"
         (outcome "contract-violated") state)
  in
  let refused name =
    object_variant
      [
        outcome name;
        "readonly rule: string";
        "readonly reason: string";
        Printf.sprintf "readonly state: %s" state;
      ]
  in
  union_type (result_type model)
    ([
       object_variant
         [
           outcome "transitioned";
           "readonly rule: string";
           Printf.sprintf "readonly state: %s" state;
           Printf.sprintf "readonly commands: readonly %s[]" (command_type model);
         ];
       refused "rejected";
       refused "ignored";
       unhandled;
     ]
    @ if has_fns model then [ contract_violated ] else [])

let audit_record ~(model : model) =
  L.concat
    [
      L.line "/** Pure structured audit record with OpenTelemetry-friendly attribute names. */";
      L.text
        (Printf.sprintf
           {|export type %s = {
  readonly "orthos.domain": string;
  readonly "orthos.version": number;
  readonly "orthos.entity_id": string;
  readonly "orthos.event": string;
  readonly "orthos.outcome": %s["outcome"];
  readonly "orthos.rule_id": string | null;
  readonly "orthos.reason": string | null;
  readonly "orthos.from_state": %s["tag"];
  readonly "orthos.to_state": %s["tag"];
  readonly "orthos.commands": readonly string[];
};
|}
           (audit_type model) (result_type model) (state_type model) (state_type model));
      L.blank;
    ]

let event_errors ~(model : model) =
  L.concat
    [
      L.text
        {|/** Why `parseEvent` refuses raw input. */
export type EventError =
  | { readonly kind: "unknown-event"; readonly tag: unknown }
  | { readonly kind: "missing-field"; readonly field: string }
  | { readonly kind: "bad-field"; readonly field: string; readonly expected: string }
  | { readonly kind: "unknown-enum"; readonly field: string; readonly enum: string; readonly value: unknown }
  | { readonly kind: "unknown-state"; readonly field: string; readonly value: unknown };
|};
      L.blank;
      union_type (parse_event_result_type model)
        (List.map variant
           [
             Printf.sprintf "{ readonly ok: true; readonly event: %s }" (event_type model);
             "{ readonly ok: false; readonly errors: readonly EventError[] }";
           ]);
      L.blank;
    ]

(* The types of a core: its values, its step, and what is persisted and parsed *)
let section ~mode ~(migrations : Migration_chain.hop list) ~(model : model) =
  L.concat
    [
      value_types ~model;
      Ts_named.named_types ~mode ~model;
      state_types ~mode ~model;
      event_types ~mode ~model;
      command_types ~mode ~model;
      L.when_ (has_configs model) (fun () -> Ts_config.types ~mode ~model);
      L.when_ (has_fns model) (fun () -> Ts_fns.types ~mode ~model);
      step_result ~model;
      L.blank;
      audit_record ~model;
      Ts_invariants.restore_error_type ~has_migrations:(migrations <> []) ~model;
      Ts_create.types ~mode ~model model.initial;
      Ts_codec.types ~model model.identity;
      event_errors ~model;
    ]
