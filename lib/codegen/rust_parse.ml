open Ears.Ast
open Model.Ir
open Rust_syntax
open Rust_payload

(* The raw form of a value: what a shell's storage layer fills in without
   knowing the spec. States, enum values and sub-machine statuses are
   names; Maps are lists of pairs. *)
let rec raw_ty = function
  | TNamed n -> raw_ty n.named_base
  | TInt -> "i64"
  | TBool -> "bool"
  | TString | TState _ | TRef _ | TEnum _ -> "String"
  | TSet t -> Printf.sprintf "Vec<%s>" (raw_ty t)
  | TMap (k, v) -> Printf.sprintf "Vec<(%s, %s)>" (raw_ty k) (raw_ty v)

let bad_field path expected =
  Layout.linef "errors.push(RestoreError::BadField { field: %s, expected: %s });" path
    (string_lit expected)

let missing_field path = Layout.linef "errors.push(RestoreError::MissingField { field: %s });" path
let unreadable path expected = Layout.concat [ bad_field path expected; Layout.line "None" ]

let named ~base ~path (n : named) =
  match n.named_range with
  | None -> Layout.text (Printf.sprintf "%s.map(%s::from)" base n.named_name)
  | Some _ ->
      braces
        (Printf.sprintf "match %s.map(%s::try_from) {" base n.named_name)
        (Layout.concat
           [
             Layout.line "Some(Ok(value)) => Some(value),";
             braces "Some(Err(_)) => {" (unreadable path (describe_named n));
             Layout.line "None => None,";
           ])

let by_name ~v ~path ty =
  let type_name = Option.get (named_type ty) in
  braces
    (Printf.sprintf "match %s::from_name(&%s) {" type_name v)
    (Layout.concat
       [
         Layout.line "Some(value) => Some(value),";
         braces "None => {" (unreadable path (string_of_ty ty));
       ])

let set_value ~d ~inner ~v ~path ty t =
  let at = Printf.sprintf "format!(\"{}[{}]\", %s, i%s)" path d in
  let duplicate =
    braces
      (Printf.sprintf "Some(y%s) if out%s.contains(&y%s) => {" d d d)
      (Layout.concat
         [ bad_field at (string_of_ty ty ^ " without duplicates"); Layout.linef "ok%s = false;" d ])
  in
  braces "{"
    (Layout.concat
       [
         Layout.linef "let mut ok%s = true;" d;
         Layout.linef "let mut out%s = Vec::new();" d;
         braces
           (Printf.sprintf "for (i%s, x%s) in %s.into_iter().enumerate() {" d d v)
           (braces
              (Printf.sprintf "match %s {" (inner t ("x" ^ d) at))
              (Layout.concat
                 [
                   duplicate;
                   Layout.linef "Some(y%s) => out%s.push(y%s)," d d d;
                   Layout.linef "None => ok%s = false," d;
                 ]));
         Layout.linef "if ok%s { Some(out%s) } else { None }" d d;
       ])

let enum_map_entry ~d ~inner ~path ~ty e vt =
  let at = "path" ^ d in
  let key =
    braces ~footer:"};"
      (Printf.sprintf "let key%s = match %s::from_name(&k%s) {" d e d)
      (Layout.concat
         [
           Layout.line "Some(key) => Some(key),";
           braces "None => {" (unreadable (at ^ ".clone()") e);
         ])
  in
  Layout.concat
    [
      Layout.linef "let path%s = format!(\"{}[{}]\", %s, k%s);" d path d;
      key;
      Layout.text (Printf.sprintf "let value%s = %s;" d (inner vt ("x" ^ d) (at ^ ".clone()")));
      braces
        (Printf.sprintf "match (key%s, value%s) {" d d)
        (Layout.concat
           [
             braces
               (Printf.sprintf "(Some(key), _) if seen%s[key as usize] => {" d)
               (Layout.concat
                  [
                    bad_field at (string_of_ty ty ^ " without duplicate keys");
                    Layout.linef "ok%s = false;" d;
                  ]);
             braces "(Some(key), value) => {"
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
  let n = List.length (enum_values model e) in
  braces "{"
    (Layout.concat
       [
         Layout.linef "let mut ok%s = true;" d;
         Layout.linef "let mut seen%s = [false; %d];" d n;
         Layout.linef "let mut slots%s: [Option<%s>; %d] = std::array::from_fn(|_| None);" d
           (rust_ty vt) n;
         braces
           (Printf.sprintf "for (k%s, x%s) in %s.into_iter() {" d d v)
           (enum_map_entry ~d ~inner ~path ~ty e vt);
         braces
           (Printf.sprintf "for key in %s::ALL {" e)
           (braces
              (Printf.sprintf "if !seen%s[key as usize] {" d)
              (Layout.concat
                 [
                   Layout.linef
                     "errors.push(RestoreError::MissingField { field: format!(\"{}[{}]\", %s, \
                      key.name()) });"
                     path;
                   Layout.linef "ok%s = false;" d;
                 ]));
         if_else (Printf.sprintf "ok%s" d)
           (Layout.linef "Some(%s(slots%s.map(|slot| slot.expect(\"every key holds a value\"))))"
              (total_map e) d)
           (Layout.line "None");
       ])

let map_value ~d ~inner ~v ~path ty kt vt =
  let at = "path" ^ d in
  braces "{"
    (Layout.concat
       [
         Layout.linef "let mut ok%s = true;" d;
         Layout.linef "let mut out%s = std::collections::BTreeMap::new();" d;
         braces
           (Printf.sprintf "for (k%s, x%s) in %s.into_iter() {" d d v)
           (Layout.concat
              [
                Layout.linef "let path%s = format!(\"{}[{}]\", %s, k%s);" d path d;
                Layout.text
                  (Printf.sprintf "let key%s = %s;" d (inner kt ("k" ^ d) (at ^ ".clone()")));
                Layout.text
                  (Printf.sprintf "let value%s = %s;" d (inner vt ("x" ^ d) (at ^ ".clone()")));
                braces
                  (Printf.sprintf "match (key%s, value%s) {" d d)
                  (Layout.concat
                     [
                       braces
                         (Printf.sprintf "(Some(key), Some(_)) if out%s.contains_key(&key) => {" d)
                         (Layout.concat
                            [
                              bad_field at (string_of_ty ty ^ " without duplicate keys");
                              Layout.linef "ok%s = false;" d;
                            ]);
                       braces "(Some(key), Some(value)) => {"
                         (Layout.linef "out%s.insert(key, value);" d);
                       Layout.linef "(Some(_), None) | (None, _) => ok%s = false," d;
                     ]);
              ]);
         Layout.linef "if ok%s { Some(out%s) } else { None }" d d;
       ])

(* An expression of type [Option<T>] for [v], the raw value of a field of type [ty] (T), at [path]
   (a [String] expression): [None] when it cannot be read, after pushing the errors to [errors].
   [depth] names the bound variables of nested collections apart. The result is the text of the
   expression: its lines after the first are indented relative to the line it is spliced into. *)
let rec restore_value ~(model : model) ~depth ty v path =
  let d = string_of_int (depth + 1) in
  let inner ty v path = restore_value ~model ~depth:(depth + 1) ty v path in
  match ty with
  | TInt | TBool | TString -> Printf.sprintf "Some(%s)" v
  | TNamed n -> fragment (named ~base:(restore_value ~model ~depth n.named_base v path) ~path n)
  | TState _ | TRef _ | TEnum _ -> fragment (by_name ~v ~path ty)
  | TSet t -> fragment (set_value ~d ~inner ~v ~path ty t)
  | TMap (TEnum e, vt) -> fragment (enum_map_value ~model ~d ~inner ~v ~path ty e vt)
  | TMap (kt, vt) -> fragment (map_value ~d ~inner ~v ~path ty kt vt)

let is_plain_raw_ty = function
  | TInt | TBool | TString -> true
  | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> false

let model_uses_require_field (model : model) =
  List.exists (fun (f, ty) -> f <> model.state_field && is_plain_raw_ty ty) model.fields

(* The raw record's status field, read as a state name *)
let parse_status ~status_var (model : model) =
  braces ~footer:"};"
    (Printf.sprintf "let %s = match raw_state.%s {" status_var model.state_field)
    (Layout.concat
       [
         braces "None => {"
           (Layout.concat
              [
                missing_field
                  (Printf.sprintf "String::from(%s)" (string_lit ("state." ^ model.state_field)));
                Layout.line "None";
              ]);
         braces ~footer:"}," "Some(tag) => match Status::from_name(&tag) {"
           (Layout.concat
              [
                Layout.line "Some(status) => Some(status),";
                braces "None => {"
                  (Layout.concat
                     [
                       Layout.line "errors.push(RestoreError::UnknownState { tag });";
                       Layout.line "None";
                     ]);
              ]);
       ])

let parse_field ~model ~local (f, ty) =
  if is_plain_raw_ty ty then
    Layout.linef "let %s = require_field(raw_state.%s, %s, errors);" (local f) f
      (string_lit ("state." ^ f))
  else
    let path = Printf.sprintf "String::from(%s)" (string_lit ("state." ^ f)) in
    braces ~footer:"};"
      (Printf.sprintf "let %s = match raw_state.%s {" (local f) f)
      (Layout.concat
         [
           braces "None => {" (Layout.concat [ missing_field path; Layout.line "None" ]);
           Layout.text
             (Printf.sprintf "Some(value) => %s," (restore_value ~model ~depth:0 ty "value" path));
         ])

(* A payload is read by the status: its fields are missing or ill-typed only in a state that has
   them *)
let parse_payload ~(model : model) ~local ~status_var =
  let arm st =
    match payload_of model st with
    | [] ->
        Layout.linef "Some(Status::%s) => Some(%s)," st (payload_variant ~prefix:"" ~model st [])
    | fs ->
        braces
          (Printf.sprintf "Some(Status::%s) => {" st)
          (Layout.concat
             (List.map (parse_field ~model ~local) fs
             @ [
                 braces
                   (Printf.sprintf "match %s {" (tuple (List.map (fun (f, _) -> local f) fs)))
                   (Layout.concat
                      [
                        Layout.linef "%s => Some(%s),"
                          (tuple (List.map (fun (f, _) -> Printf.sprintf "Some(%s)" (local f)) fs))
                          (payload_variant ~prefix:"" ~model st
                             (List.map (fun (f, _) -> (f, local f)) fs));
                        Layout.line "_ => None,";
                      ]);
               ]))
  in
  braces ~footer:"};"
    (Printf.sprintf "let payload = match %s {" status_var)
    (Layout.concat (List.map arm model.states @ [ Layout.line "None => None," ]))

(* The body of a function that reads a raw record into a state, or pushes every error found *)
let parse_raw_body ~state_struct ~(model : model) =
  let fields = List.filter (fun (f, _) -> f <> model.state_field) model.fields in
  let local f = clean_rust_local ~reserved:[ "raw_state"; "errors"; "payload"; "status" ] f in
  let status_var = if model.state_field = "status" then "status" else local model.state_field in
  let fields =
    if has_payloads model then List.filter (fun (f, _) -> not (is_payload_field model f)) fields
    else fields
  in
  let all =
    (if has_payloads model then ("payload", "payload") else (model.state_field, status_var))
    :: List.map (fun (f, _) -> (f, local f)) fields
  in
  let lhs = tuple (List.map (fun (_, v) -> Printf.sprintf "Some(%s)" v) all) in
  let rhs = tuple (List.map snd all) in
  Layout.concat
    [
      parse_status ~status_var model;
      Layout.concat (List.map (parse_field ~model ~local) fields);
      Layout.when_ (has_payloads model) (fun () -> parse_payload ~model ~local ~status_var);
      Layout.blank;
      Layout.fit
        ~flat:(Printf.sprintf "let %s = %s else {" lhs rhs)
        (Layout.concat
           [ Layout.linef "let %s =" lhs; Layout.indent (Layout.line rhs); Layout.line "else {" ]);
      Layout.indent (Layout.line "return None;");
      Layout.line "};";
      Layout.blank;
      braces ~footer:"})"
        (Printf.sprintf "Some(%s {" state_struct)
        (Layout.concat
           (List.map (fun (f, v) -> Layout.linef "%s," (field_assign ~field:f ~local:v)) all));
    ]
