open Ears.Ast
open Model.Ir
open Rust_syntax

let event_enum (model : model) = model.domain ^ "Event"

let declaration (model : model) =
  let variant (ev_name, rules) =
    match (List.hd rules).params with
    | [] -> Layout.linef "%s," ev_name
    | params ->
        brace_lit ~suffix:"," ev_name
          (List.map (fun (pname, pty) -> Printf.sprintf "%s: %s" pname (rust_ty pty)) params)
  in
  let name_arm (ev_name, rules) =
    let pattern =
      match (List.hd rules).params with
      | [] -> Printf.sprintf "%s::%s" (event_enum model) ev_name
      | _ :: _ -> Printf.sprintf "%s::%s { .. }" (event_enum model) ev_name
    in
    Layout.linef "%s => %s," pattern (string_lit ev_name)
  in
  let grouped = rules_by_event model.event_rules in
  Layout.concat
    [
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces
        (Printf.sprintf "pub enum %s {" (event_enum model))
        (Layout.concat (List.map variant grouped));
      Layout.blank;
      braces
        (Printf.sprintf "impl %s {" (event_enum model))
        (Layout.concat
           [
             docs [ "The event tag name." ];
             braces "pub fn name(&self) -> &'static str {"
               (if grouped = [] then Layout.line "match *self {}"
                else braces "match self {" (Layout.concat (List.map name_arm grouped)));
           ]);
      Layout.blank;
    ]

(* The readers of the scalar parameter types some event takes *)
let scalar_readers (model : model) =
  let param_tys =
    List.concat_map
      (fun (_, rules) -> List.map snd (List.hd rules).params)
      (rules_by_event model.event_rules)
  in
  let reader ty source =
    Layout.when_ (List.mem ty param_tys) (fun () ->
        Layout.concat [ Layout.text source; Layout.blank ])
  in
  Layout.concat
    [
      reader TInt Runtime.rust_read_event_int;
      reader TBool Runtime.rust_read_event_bool;
      reader TString Runtime.rust_read_event_string;
    ]

(* The value of a parameter: read by a scalar reader, or parsed from the raw value *)
let parameter ~model ~local (pname, pty) =
  let v = local pname in
  let reader name = Layout.linef "let %s = %s(raw, %s, &mut errors);" v name (string_lit pname) in
  match pty with
  | TInt -> reader "read_event_int"
  | TBool -> reader "read_event_bool"
  | TString -> reader "read_event_string"
  | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ ->
      let path = Printf.sprintf "String::from(%s)" (string_lit pname) in
      braces ~footer:"};"
        (Printf.sprintf "let %s = match raw.fields.get(%s) {" v (string_lit pname))
        (Layout.concat
           [
             braces "None => {"
               (Layout.concat
                  [
                    Layout.linef "errors.push(EventError::MissingField { field: %s });" path;
                    Layout.line "None";
                  ]);
             Layout.text
               (Printf.sprintf "Some(v) => %s,"
                  (Rust_event_value.parse_event_value ~model ~depth:0 pty "v" path));
           ])

(* The arm that builds the event once every parameter parsed *)
let constructor_arm ~event_enum ~ev_name locals =
  let pattern = tuple (List.map (fun (_, v) -> Printf.sprintf "Some(%s)" v) locals) in
  let fields = List.map (fun (p, v) -> field_assign ~field:p ~local:v) locals in
  let head = Printf.sprintf "%s::%s" event_enum ev_name in
  let flat =
    Printf.sprintf "%s if errors.is_empty() => Ok(%s { %s })," pattern head
      (String.concat ", " fields)
  in
  Layout.fit ~flat
    (Layout.concat
       [
         Layout.line pattern;
         Layout.indent (Layout.line "if errors.is_empty() =>");
         Layout.line "{";
         Layout.indent (brace_lit ~prefix:"Ok(" ~suffix:")" head fields);
         Layout.line "}";
       ])

let event_arm ~(model : model) (ev_name, rules) =
  match (List.hd rules).params with
  | [] -> Layout.linef "%s => Ok(%s::%s)," (string_lit ev_name) (event_enum model) ev_name
  | params ->
      let local p = clean_rust_local ~reserved:[ "raw"; "errors" ] p in
      let locals = List.map (fun (p, _) -> (p, local p)) params in
      braces
        (Printf.sprintf "%s => {" (string_lit ev_name))
        (Layout.concat
           ([ Layout.line "let mut errors = Vec::new();" ]
           @ List.map (parameter ~model ~local) params
           @ [
               Layout.blank;
               braces
                 (Printf.sprintf "match %s {" (tuple (List.map snd locals)))
                 (Layout.concat
                    [
                      constructor_arm ~event_enum:(event_enum model) ~ev_name locals;
                      Layout.line "_ => Err(errors),";
                    ]);
             ]))

let parse_event (model : model) =
  let grouped = rules_by_event model.event_rules in
  let unknown = "Err(vec![EventError::UnknownEvent { tag: raw.tag.clone() }])" in
  let arms =
    List.concat
      (List.mapi
         (fun idx ((_, rules) as event) ->
           let has_params = (List.hd rules).params <> [] in
           (if idx > 0 && has_params then [ Layout.blank ] else []) @ [ event_arm ~model event ])
         grouped)
  in
  Layout.concat
    [
      docs
        [
          Printf.sprintf "Validates raw input into a typed `%s`, or returns all validation errors."
            (event_enum model);
        ];
      braces
        (Printf.sprintf "pub fn parse_event(raw: &RawEvent) -> Result<%s, Vec<EventError>> {"
           (event_enum model))
        (if grouped = [] then Layout.line unknown
         else
           braces "match raw.tag.as_str() {"
             (Layout.concat (arms @ [ Layout.blank; Layout.linef "_ => %s," unknown ])));
      Layout.blank;
    ]

let layout (model : model) =
  Layout.concat
    [
      declaration model;
      Layout.text Runtime.rust_event_types;
      Layout.blank;
      scalar_readers model;
      parse_event model;
    ]
