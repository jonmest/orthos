open Ears.Ast
open Model.Ir
open Ts_syntax
module L = Layout

let clean_local ~mode ~reserved name =
  let sf = ts_field ~mode name in
  if List.mem sf reserved then sf ^ "_" else sf

let prop_assign ~field ~local = if field = local then field else Printf.sprintf "%s: %s" field local

let one_of ~expected values =
  Printf.sprintf "parseOneOf([%s] as const, %s)"
    (String.concat ", " (List.map string_lit values))
    (string_lit expected)

(* A parser (a [FieldParser<T>]) of a persisted value of type [ty] *)
let rec parser ~(model : model) ty =
  match ty with
  | TInt -> "parseIntField"
  | TBool -> "parseBoolField"
  | TString -> "parseStringField"
  | TState _ -> one_of ~expected:"State" model.states
  | TRef alias -> one_of ~expected:alias (sub_machine_states model alias)
  | TEnum e -> one_of ~expected:e (enum_values model e)
  | TNamed n ->
      Printf.sprintf "parseNamedField(%s, %s.of, %s)" (parser ~model n.named_base) n.named_name
        (string_lit (describe_named n))
  | TSet t ->
      Printf.sprintf "parseSetField(%s, %s)" (parser ~model t) (string_lit (string_of_ty ty))
  | TMap (TEnum e, v) ->
      Printf.sprintf "parseTotalMapField([%s] as const, %s, %s, %s)"
        (String.concat ", " (List.map string_lit (enum_values model e)))
        (one_of ~expected:e (enum_values model e))
        (parser ~model v)
        (string_lit (string_of_ty ty))
  | TMap (k, v) ->
      (* Records are keyed by strings: an Int key is its decimal string *)
      let key = if erase k = TInt then "parseIntKey" else parser ~model k in
      Printf.sprintf "parseMapField(%s, %s, %s)" key (parser ~model v)
        (string_lit (string_of_ty ty))

let rec event_parser ~(model : model) ty =
  match ty with
  | TInt -> "parseIntField"
  | TBool -> "parseBoolField"
  | TString -> "parseStringField"
  | TState _ ->
      Printf.sprintf "parseStateField([%s] as const)"
        (String.concat ", " (List.map string_lit model.states))
  | TRef alias ->
      Printf.sprintf "parseStateField([%s] as const)"
        (String.concat ", " (List.map string_lit (sub_machine_states model alias)))
  | TEnum e ->
      Printf.sprintf "parseEnumField([%s] as const, %s)"
        (String.concat ", " (List.map string_lit (enum_values model e)))
        (string_lit e)
  | TNamed n ->
      Printf.sprintf "parseNamedField(%s, %s.of, %s)"
        (event_parser ~model n.named_base)
        n.named_name
        (string_lit (describe_named n))
  | TSet t ->
      Printf.sprintf "parseSetField(%s, %s)" (event_parser ~model t) (string_lit (string_of_ty ty))
  | TMap (TEnum e, v) ->
      let vals = String.concat ", " (List.map string_lit (enum_values model e)) in
      Printf.sprintf "parseTotalMapField([%s] as const, parseEnumField([%s] as const, %s), %s, %s)"
        vals vals (string_lit e) (event_parser ~model v)
        (string_lit (string_of_ty ty))
  | TMap (k, v) ->
      let key = if erase k = TInt then "parseIntKey" else event_parser ~model k in
      Printf.sprintf "parseMapField(%s, %s, %s)" key (event_parser ~model v)
        (string_lit (string_of_ty ty))

let tag_parser ~(model : model) =
  L.concat
    [
      L.line "const tag = readField(";
      L.indent ~by:2
        (L.concat
           [
             L.line "record,";
             L.linef "%s," (string_lit model.state_field);
             L.line "errors,";
             L.line "(value, _field, errs) => {";
             L.indent ~by:2
               (L.concat
                  [
                    L.linef "const found = ([%s] as const).find((s) => s === value);"
                      (String.concat ", " (List.map string_lit model.states));
                    L.line "if (found === undefined) {";
                    L.line "  errs.push({ kind: \"unknown-state\", tag: value });";
                    L.line "}";
                    L.line "return found;";
                  ]);
             L.line "},";
             L.linef "%s," (string_lit ("state." ^ model.state_field));
           ]);
      L.line ");";
    ]

let payload_case ~mode ~model ~local ~parse_field (st, fs) =
  let undefined_test =
    String.concat " || " (List.map (fun (f, _) -> local f ^ " === undefined") fs)
  in
  let assigns =
    List.map (fun (f, _) -> prop_assign ~field:(ts_field ~mode f) ~local:(local f)) fs
  in
  L.concat
    [
      L.linef "case %s: {" (string_lit st);
      L.indent ~by:2
        (L.concat
           [
             L.concat (List.map (parse_field ~model) fs);
             L.line "payload =";
             L.indent ~by:2
               (L.concat
                  [
                    L.line undefined_test;
                    L.line "  ? undefined";
                    L.linef "  : { %s };" (String.concat ", " assigns);
                  ]);
             L.line "break;";
           ]);
      L.line "}";
    ]

(* A payload is read by the status: its fields are missing or ill-typed
   only in a state that has them *)
let payload_switch ~mode ~model ~local ~parse_field =
  L.concat
    [
      L.line "let payload: Record<string, unknown> | undefined = {};";
      L.line "switch (tag) {";
      L.indent ~by:2
        (L.concat (List.map (payload_case ~mode ~model ~local ~parse_field) model.payloads));
      L.line "}";
    ]

(* [parse_state ~fn_name ~state_type ~model] reads a state of [model] from a
   persisted record *)
let parse_state ~mode ~fn_name ~state_type ~(model : model) =
  let fields = List.filter (fun (f, _) -> f <> model.state_field) model.fields in
  let reserved = [ "record"; "errors"; "tag"; "payload" ] in
  let local f = clean_local ~mode ~reserved f in
  let shared = if has_payloads model then entity_fields model else fields in
  let parse_field ~model (f, ty) =
    L.linef "const %s = readField(record, %s, errors, %s, %s);" (local f) (string_lit f)
      (parser ~model ty)
      (string_lit ("state." ^ f))
  in
  let required =
    ("tag" :: List.map (fun (f, _) -> local f) shared)
    @ if has_payloads model then [ "payload" ] else []
  in
  let guard =
    "errors.length > 0 || "
    ^ String.concat " || " (List.map (fun v -> v ^ " === undefined") required)
  in
  let state_fields =
    ("tag" :: List.map (fun (f, _) -> prop_assign ~field:(ts_field ~mode f) ~local:(local f)) shared)
    @ if has_payloads model then [ "...payload" ] else []
  in
  L.concat
    [
      L.linef
        "function %s(record: Record<string, unknown>, errors: RestoreError[]): %s | undefined {"
        fn_name state_type;
      L.indent ~by:2
        (L.concat
           [
             tag_parser ~model;
             L.concat (List.map (parse_field ~model) shared);
             L.when_ (has_payloads model) (fun () ->
                 L.concat [ L.blank; payload_switch ~mode ~model ~local ~parse_field ]);
             L.blank;
             block (if_head guard) (L.line "return undefined;");
             L.blank;
             object_lit ~prefix:"return "
               ~suffix:(Printf.sprintf " as unknown as %s;" state_type)
               state_fields;
           ]);
      L.line "}";
      L.blank;
    ]
