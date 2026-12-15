open Ears.Ast
open Model.Ir
open Rust_syntax
open Rust_payload
open Rust_fns
open Rust_parse

(* [e] read through a reference: [&x] is [x] *)
let deref e =
  if String.length e > 0 && e.[0] = '&' then String.sub e 1 (String.length e - 1) else "*" ^ e

let place e = if String.length e > 0 && e.[0] = '&' then String.sub e 1 (String.length e - 1) else e

(* The raw form of the value [e] refers to (an expression of type [&ty]) *)
let rec encode_value ~depth ty e =
  let x = Printf.sprintf "x%d" depth and k = Printf.sprintf "k%d" depth in
  match ty with
  | TInt | TBool -> deref e
  | TString -> place e ^ ".clone()"
  | TNamed n -> (
      match erase n.named_base with
      | TString -> place e ^ ".as_str().to_string()"
      | TInt | TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ ->
          place e ^ ".get()")
  | TState _ | TRef _ | TEnum _ -> place e ^ ".name().to_string()"
  | TSet t ->
      Printf.sprintf "%s.iter().map(|%s| %s).collect()" (place e) x
        (encode_value ~depth:(depth + 1) t x)
  | TMap (TEnum en, v) ->
      Printf.sprintf "%s::ALL.iter().map(|%s| (%s.name().to_string(), %s)).collect()" en k k
        (encode_value ~depth:(depth + 1) v ("&" ^ place e ^ "[*" ^ k ^ "]"))
  | TMap (kt, v) ->
      Printf.sprintf "%s.iter().map(|(%s, %s)| (%s, %s)).collect()" (place e) k x
        (encode_value ~depth:(depth + 1) kt k)
        (encode_value ~depth:(depth + 1) v x)

let raw_struct (model : model) = model.domain ^ "Raw"
let state_struct (model : model) = model.domain ^ "State"

let spec_constant (model : model) (identity : identity) =
  Layout.concat
    [
      docs [ "The spec this core was generated from." ];
      textf
        {|pub const SPEC: Spec = Spec {
    name: %s,
    version: %d,
    hash: %s,
};
|}
        (string_lit model.domain) identity.version (string_lit identity.hash);
      Layout.blank;
    ]

let raw_declaration (model : model) =
  let fields = List.filter (fun (f, _) -> f <> model.state_field) model.fields in
  Layout.concat
    [
      docs
        [
          Printf.sprintf "A persisted %s as storage holds it, before `restore` reads it:"
            model.entity_name;
          "every field optional, states and enum values by name, Maps as lists";
          "of pairs.";
        ];
      Layout.line "#[derive(Debug, Clone, Default, PartialEq, Eq)]";
      braces
        (Printf.sprintf "pub struct %s {" (raw_struct model))
        (Layout.concat
           (Layout.linef "pub %s: Option<String>," model.state_field
           :: List.map (fun (f, ty) -> Layout.linef "pub %s: Option<%s>," f (raw_ty ty)) fields));
      Layout.blank;
    ]

(* The raw state of any supported version *)
let raw_state_enum (model : model) ~migrations (identity : identity) =
  Layout.concat
    [
      docs [ "The raw persisted state of any supported version." ];
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces "pub enum RawState {"
        (Layout.concat
           (List.map
              (fun h ->
                let v = Migration_chain.old_version h in
                Layout.linef "V%d(v%d::Raw)," v v)
              migrations
           @ [ Layout.linef "V%d(%s)," identity.version (raw_struct model) ]));
      Layout.blank;
    ]

let persisted_types (model : model) ~has_migrations =
  Layout.concat
    [
      docs [ "A persisted record: the spec it belongs to, and the state." ];
      Layout.line "#[derive(Debug, Clone, Default, PartialEq, Eq)]";
      braces "pub struct Persisted {"
        (Layout.concat
           [
             Layout.line "pub spec: Option<String>,";
             Layout.line "pub version: Option<i64>,";
             Layout.line "pub hash: Option<String>,";
             Layout.linef "pub state: Option<%s>,"
               (if has_migrations then "RawState" else raw_struct model);
           ]);
      Layout.blank;
      docs [ "A restored state, and the migration clauses applied to it." ];
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces "pub struct Restored {"
        (Layout.concat
           [
             Layout.linef "pub state: %s," (state_struct model);
             Layout.line "pub migrated: Vec<&'static str>,";
           ]);
      Layout.blank;
    ]

let encode_function (model : model) ~has_migrations (identity : identity) =
  let fields = List.filter (fun (f, _) -> f <> model.state_field) model.fields in
  let field (f, ty) =
    if is_payload_field model f then
      Layout.linef "%s: %s," f
        (payload_match ~prefix:"" ~model ~state:"state" f
           ~some:(fun f -> Printf.sprintf "Some(%s)" (encode_value ~depth:0 ty f))
           ~none:"None")
    else Layout.linef "%s: Some(%s)," f (encode_value ~depth:0 ty ("&state." ^ f))
  in
  let raw =
    braces
      ~footer:(if has_migrations then "}))," else "}),")
      (if has_migrations then
         Printf.sprintf "state: Some(RawState::V%d(%s {" identity.version (raw_struct model)
       else Printf.sprintf "state: Some(%s {" (raw_struct model))
      (Layout.concat
         (Layout.linef "%s: Some(%s.name().to_string())," model.state_field
            (status_of ~model "state")
         :: List.map field fields))
  in
  Layout.concat
    [
      docs [ "The persisted record of a state, for `restore` to read back." ];
      braces
        (Printf.sprintf "pub fn encode(state: &%s) -> Persisted {" (state_struct model))
        (braces "Persisted {"
           (Layout.concat
              [
                Layout.line "spec: Some(SPEC.name.to_string()),";
                Layout.line "version: Some(SPEC.version),";
                Layout.line "hash: Some(SPEC.hash.to_string()),";
                raw;
              ]));
      Layout.blank;
    ]

let parse_current_raw (model : model) =
  Layout.concat
    [
      braces
        (Printf.sprintf
           "fn parse_current_raw(raw_state: %s, errors: &mut Vec<RestoreError>) -> Option<%s> {"
           (raw_struct model) (state_struct model))
        (parse_raw_body ~state_struct:(state_struct model) ~model);
      Layout.blank;
    ]

let spec_check (model : model) =
  braces "match raw.spec.as_deref() {"
    (Layout.concat
       [
         Layout.line
           "None => errors.push(RestoreError::MissingField { field: String::from(\"spec\") }),";
         braces ~footer:"}),"
           "Some(spec) if spec != SPEC.name => errors.push(RestoreError::BadField {"
           (Layout.concat
              [
                Layout.line "field: String::from(\"spec\"),";
                Layout.linef "expected: %s," (string_lit (string_lit model.domain));
              ]);
         Layout.line "Some(_) => {}";
       ])

let version_check ~migrations =
  let version_or_older =
    String.concat ""
      (List.map
         (fun h -> Printf.sprintf " || v == v%d::SPEC.version" (Migration_chain.old_version h))
         migrations)
  in
  let hash_check ~spec =
    braces
      (Printf.sprintf "if hash != %s.hash {" spec)
      (Layout.line "errors.push(RestoreError::HashMismatch { version: v, hash })")
  in
  let migration_arm h =
    let v = Migration_chain.old_version h in
    braces
      (Printf.sprintf "(Some(v), Some(hash)) if v == v%d::SPEC.version => {" v)
      (hash_check ~spec:(Printf.sprintf "v%d::SPEC" v))
  in
  braces "match (raw.version, raw.hash) {"
    (Layout.concat
       ([
          Layout.line
            "(None, _) => errors.push(RestoreError::MissingField { field: \
             String::from(\"version\") }),";
          braces
            (Printf.sprintf "(Some(v), None) if v == SPEC.version%s => {" version_or_older)
            (Layout.line "errors.push(RestoreError::MissingField { field: String::from(\"hash\") })");
          braces "(Some(v), Some(hash)) if v == SPEC.version => {" (hash_check ~spec:"SPEC");
        ]
       @ List.map migration_arm migrations
       @ [
           braces "(Some(version), _) => {"
             (Layout.line "errors.push(RestoreError::UnknownVersion { version })");
         ]))

(* What [restore] reads before it looks at the state: the spec, then the version and hash *)
let restore_header_checks (model : model) ~migrations =
  Layout.concat
    [
      spec_check model;
      Layout.blank;
      version_check ~migrations;
      Layout.blank;
      braces ~footer:"};" "let Some(raw_state) = raw.state else {"
        (Layout.concat
           [
             Layout.line
               "errors.push(RestoreError::MissingField { field: String::from(\"state\") });";
             Layout.line "return Err(errors);";
           ]);
      braces "if !errors.is_empty() {" (Layout.line "return Err(errors);");
      Layout.blank;
    ]

(* The restored state when its invariants hold, or the violations *)
let check_invariants (model : model) =
  Layout.concat
    [
      Layout.linef "let violations = invariant_errors(&state%s);" (context_arg model);
      if_else "violations.is_empty()"
        (Layout.line "Ok(Restored { state, migrated: Vec::new() })")
        (Layout.line "Err(violations)");
    ]

let parse_current ~raw =
  braces ~footer:"};"
    (Printf.sprintf "let Some(state) = parse_current_raw(%s, &mut errors) else {" raw)
    (Layout.line "return Err(errors);")

let restore_by_version (model : model) ~migrations (identity : identity) =
  let host_methods = Migration_chain.host_methods migrations in
  let migration_arm idx h =
    let v = Migration_chain.old_version h in
    let tail = List.filteri (fun i _ -> i >= idx) migrations in
    let tail_uses_host =
      List.exists
        (fun h' ->
          let vo = Migration_chain.old_version h' in
          List.exists (fun (m : Migration_chain.host_method) -> m.hop_old_version = vo) host_methods)
        tail
    in
    braces
      (Printf.sprintf "(Some(v), RawState::V%d(raw_old)) if v == v%d::SPEC.version => {" v v)
      (Layout.concat
         [
           braces ~footer:"};"
             (Printf.sprintf "let Some(old_state) = v%d::parse_raw(raw_old, &mut errors) else {" v)
             (Layout.line "return Err(errors);");
           Layout.linef "migrate_from_v%d(&old_state%s%s)" v
             (if tail_uses_host then ", host" else "")
             (context_arg model);
         ])
  in
  braces "match (raw.version, raw_state) {"
    (Layout.concat
       ([
          braces
            (Printf.sprintf "(Some(v), RawState::V%d(raw_cur)) if v == SPEC.version => {"
               identity.version)
            (Layout.concat [ parse_current ~raw:"raw_cur"; check_invariants model ]);
        ]
       @ List.mapi migration_arm migrations
       @ [
           braces ~footer:"}])," "_ => Err(vec![RestoreError::BadField {"
             (Layout.concat
                [
                  Layout.line "field: String::from(\"state\"),";
                  Layout.line "expected: \"state matching version\",";
                ]);
         ]))

let restore_function (model : model) ~migrations (identity : identity) =
  let has_host = Migration_chain.host_methods migrations <> [] in
  Layout.concat
    [
      docs
        [
          "The state a persisted record holds, or every error in it: a record";
          "of another spec, version or hash, an unknown state, a missing or";
          "ill-typed field, or a violated invariant.";
        ];
      braces
        (Printf.sprintf
           "pub fn restore(raw: Persisted%s%s) -> Result<Restored, Vec<RestoreError>> {"
           (if has_host then ", host: &impl MigrationHost" else "")
           (context_param ~model ~reads:true ~calls:true))
        (Layout.concat
           [
             Layout.line "let mut errors = Vec::new();";
             Layout.blank;
             restore_header_checks model ~migrations;
             (if migrations = [] then
                Layout.concat
                  [ parse_current ~raw:"raw_state"; Layout.blank; check_invariants model ]
              else restore_by_version model ~migrations identity);
           ]);
      Layout.blank;
    ]

(* The spec, the raw record types, [encode] and [restore] *)
let layout ~(model : model) ~(migrations : Migration_chain.hop list) (identity : identity) =
  let has_migrations = migrations <> [] in
  let needs_require_field =
    model_uses_require_field model
    || List.exists
         (fun (h : Migration_chain.hop) -> model_uses_require_field h.old_model)
         (Migration_chain.frozen migrations)
  in
  Layout.concat
    [
      Layout.text Runtime.rust_spec;
      Layout.blank;
      spec_constant model identity;
      raw_declaration model;
      Layout.when_ has_migrations (fun () ->
          Layout.concat
            [ Rust_migrations.layout ~model ~migrations; raw_state_enum model ~migrations identity ]);
      persisted_types model ~has_migrations;
      encode_function model ~has_migrations identity;
      Layout.when_ needs_require_field (fun () ->
          Layout.concat [ Layout.text Runtime.rust_require_field; Layout.blank ]);
      parse_current_raw model;
      restore_function model ~migrations identity;
    ]
