open Ears.Ast
open Model.Ir
open Rust_syntax

let bad_field path expected =
  Layout.linef "errors.push(EventError::BadField { field: %s, expected: %s });" path
    (string_lit expected)

(* The arm taken by a raw value of the wrong shape *)
let wrong_shape path expected =
  braces "_ => {" (Layout.concat [ bad_field path expected; Layout.line "None" ])

let match_raw v arms = braces (Printf.sprintf "match %s {" v) (Layout.concat arms)

let scalar ~v ~path ~pattern ~value ~expected =
  match_raw v [ Layout.linef "RawValue::%s => %s," pattern value; wrong_shape path expected ]

let named ~base ~path (n : named) =
  match n.named_range with
  | None -> Layout.text (Printf.sprintf "%s.map(%s::from)" base n.named_name)
  | Some _ ->
      braces
        (Printf.sprintf "match %s.map(%s::try_from) {" base n.named_name)
        (Layout.concat
           [
             Layout.line "Some(Ok(value)) => Some(value),";
             braces "Some(Err(_)) => {"
               (Layout.concat [ bad_field path (describe_named n); Layout.line "None" ]);
             Layout.line "None => None,";
           ])

(* A name: an enum value or a state, by the type's [from_name] *)
let by_name ~v ~path ~type_name ~unknown ~expected =
  match_raw v
    [
      braces ~footer:"},"
        (Printf.sprintf "RawValue::String(s) => match %s::from_name(s) {" type_name)
        (Layout.concat
           [
             Layout.line "Some(val) => Some(val),";
             braces "None => {" (Layout.concat [ Layout.line unknown; Layout.line "None" ]);
           ]);
      wrong_shape path expected;
    ]

let enum_value ~v ~path e =
  by_name ~v ~path ~type_name:e ~expected:e
    ~unknown:
      (Printf.sprintf
         "errors.push(EventError::UnknownEnum { field: %s, enum_name: %s, value: s.clone() });" path
         (string_lit e))

let state_value ~v ~path ty =
  let type_name = Option.get (named_type ty) in
  by_name ~v ~path ~type_name ~expected:type_name
    ~unknown:
      (Printf.sprintf "errors.push(EventError::UnknownState { field: %s, value: s.clone() });" path)

let set_value ~d ~inner ~v ~path ty t =
  let at = Printf.sprintf "format!(\"{}[{}]\", %s, i%s)" path d in
  let duplicate =
    braces
      (Printf.sprintf "Some(y%s) if out%s.contains(&y%s) => {" d d d)
      (Layout.concat
         [ bad_field at (string_of_ty ty ^ " without duplicates"); Layout.linef "ok%s = false;" d ])
  in
  let loop =
    braces
      (Printf.sprintf "for (i%s, x%s) in xs%s.iter().enumerate() {" d d d)
      (braces
         (Printf.sprintf "match %s {" (inner t ("x" ^ d) at))
         (Layout.concat
            [
              duplicate;
              Layout.linef "Some(y%s) => out%s.push(y%s)," d d d;
              Layout.linef "None => ok%s = false," d;
            ]))
  in
  match_raw v
    [
      braces
        (Printf.sprintf "RawValue::List(xs%s) => {" d)
        (Layout.concat
           [
             Layout.linef "let mut ok%s = true;" d;
             Layout.linef "let mut out%s = Vec::new();" d;
             loop;
             Layout.linef "if ok%s { Some(out%s) } else { None }" d d;
           ]);
      wrong_shape path (string_of_ty ty);
    ]

(* The key of an entry of a map keyed by an enum, with its name for error paths *)
let enum_key ~d ~path e =
  braces ~footer:"};"
    (Printf.sprintf "let key%s = match k%s {" d d)
    (Layout.concat
       [
         braces ~footer:"},"
           (Printf.sprintf "RawValue::String(ks) => match %s::from_name(ks) {" e)
           (Layout.concat
              [
                Layout.line "Some(key) => Some((ks.as_str(), key)),";
                braces "None => {"
                  (Layout.concat
                     [
                       Layout.linef
                         "errors.push(EventError::UnknownEnum { field: format!(\"{}[{}]\", %s, \
                          ks), enum_name: %s, value: ks.clone() });"
                         path (string_lit e);
                       Layout.line "None";
                     ]);
              ]);
         braces ~footer:"}" "_ => {"
           (Layout.concat [ bad_field (path ^ ".clone()") e; Layout.line "None" ]);
       ])

let enum_map_entry ~d ~inner ~path ~at ~ty vt =
  Layout.concat
    [
      Layout.linef
        "let path%s = match key%s { Some((ks, _)) => format!(\"{}[{}]\", %s, ks), None => \
         %s.clone() };"
        d d path path;
      Layout.text (Printf.sprintf "let value%s = %s;" d (inner vt ("x" ^ d) (at ^ ".clone()")));
      braces
        (Printf.sprintf "match (key%s, value%s) {" d d)
        (Layout.concat
           [
             braces
               (Printf.sprintf "(Some((_, key)), _) if seen%s[key as usize] => {" d)
               (Layout.concat
                  [
                    bad_field at (string_of_ty ty ^ " without duplicate keys");
                    Layout.linef "ok%s = false;" d;
                  ]);
             braces "(Some((_, key)), value) => {"
               (Layout.concat
                  [
                    Layout.linef "seen%s[key as usize] = true;" d;
                    Layout.linef "ok%s = ok%s && value.is_some();" d d;
                    Layout.linef "slots%s[key as usize] = value;" d;
                  ]);
             Layout.linef "(None, _) => ok%s = false," d;
           ]);
    ]

let enum_map_value ~(model : model) ~d ~inner ~v ~path ty e vt =
  let at = "path" ^ d in
  let n = List.length (enum_values model e) in
  let missing =
    braces
      (Printf.sprintf "for key in %s::ALL {" e)
      (braces
         (Printf.sprintf "if !seen%s[key as usize] {" d)
         (Layout.concat
            [
              Layout.linef
                "errors.push(EventError::MissingField { field: format!(\"{}[{}]\", %s, key.name()) \
                 });"
                path;
              Layout.linef "ok%s = false;" d;
            ]))
  in
  match_raw v
    [
      braces
        (Printf.sprintf "RawValue::Map(entries%s) => {" d)
        (Layout.concat
           [
             Layout.linef "let mut ok%s = true;" d;
             Layout.linef "let mut seen%s = [false; %d];" d n;
             Layout.linef "let mut slots%s: [Option<%s>; %d] = std::array::from_fn(|_| None);" d
               (rust_ty vt) n;
             braces
               (Printf.sprintf "for (k%s, x%s) in entries%s.iter() {" d d d)
               (Layout.concat [ enum_key ~d ~path e; enum_map_entry ~d ~inner ~path ~at ~ty vt ]);
             missing;
             Layout.linef
               "if ok%s { Some(%s(slots%s.map(|slot| slot.expect(\"every key holds a value\")))) } \
                else { None }"
               d (total_map e) d;
           ]);
      wrong_shape path (string_of_ty ty);
    ]

let map_value ~d ~inner ~v ~path ty kt vt =
  let at = "path" ^ d in
  let duplicate =
    braces
      (Printf.sprintf "(Some(key), Some(_)) if out%s.contains_key(&key) => {" d)
      (Layout.concat
         [
           bad_field at (string_of_ty ty ^ " without duplicate keys");
           Layout.linef "ok%s = false;" d;
         ])
  in
  let entry =
    Layout.concat
      [
        Layout.linef "let path%s = format!(\"{}[{}]\", %s, i%s);" d path d;
        Layout.text (Printf.sprintf "let key%s = %s;" d (inner kt ("k" ^ d) (at ^ ".clone()")));
        Layout.text (Printf.sprintf "let value%s = %s;" d (inner vt ("x" ^ d) (at ^ ".clone()")));
        braces
          (Printf.sprintf "match (key%s, value%s) {" d d)
          (Layout.concat
             [
               duplicate;
               Layout.linef "(Some(key), Some(value)) => { out%s.insert(key, value); }" d;
               Layout.linef "(Some(_), None) | (None, _) => ok%s = false," d;
             ]);
      ]
  in
  match_raw v
    [
      braces
        (Printf.sprintf "RawValue::Map(entries%s) => {" d)
        (Layout.concat
           [
             Layout.linef "let mut ok%s = true;" d;
             Layout.linef "let mut out%s = std::collections::BTreeMap::new();" d;
             braces
               (Printf.sprintf "for (i%s, (k%s, x%s)) in entries%s.iter().enumerate() {" d d d d)
               entry;
             Layout.linef "if ok%s { Some(out%s) } else { None }" d d;
           ]);
      wrong_shape path (string_of_ty ty);
    ]

(* An expression of type [Option<T>] for [v] (of type [&RawValue]) at [path]
   (a [String] expression), pushing [EventError]s to [errors]. The result is
   the text of the expression: its lines after the first are indented
   relative to the line it is spliced into. *)
let rec parse_event_value ~(model : model) ~depth ty v path =
  let d = string_of_int (depth + 1) in
  let inner ty v path = parse_event_value ~model ~depth:(depth + 1) ty v path in
  fragment
    (match ty with
    | TNamed n -> named ~base:(parse_event_value ~model ~depth n.named_base v path) ~path n
    | TInt -> scalar ~v ~path ~pattern:"Int(n)" ~value:"Some(*n)" ~expected:"Int"
    | TBool -> scalar ~v ~path ~pattern:"Bool(b)" ~value:"Some(*b)" ~expected:"Bool"
    | TString -> scalar ~v ~path ~pattern:"String(s)" ~value:"Some(s.clone())" ~expected:"String"
    | TEnum e -> enum_value ~v ~path e
    | TState _ | TRef _ -> state_value ~v ~path ty
    | TSet t -> set_value ~d ~inner ~v ~path ty t
    | TMap (TEnum e, vt) -> enum_map_value ~model ~d ~inner ~v ~path ty e vt
    | TMap (kt, vt) -> map_value ~d ~inner ~v ~path ty kt vt)
