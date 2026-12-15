open Ears.Ast
open Model.Ir
open Rust_syntax
open Rust_payload
open Rust_fns
open Rust_types
open Rust_parse

let rec needs_conv = function
  | TInt | TBool | TString -> false
  | TState _ | TRef _ | TEnum _ | TNamed _ -> true
  | TSet t -> needs_conv t
  | TMap (k, v) -> needs_conv k || needs_conv v

let rec convert_carried ~old_prefix ~new_prefix ~by_ref ty expr =
  match ty with
  | TInt | TBool -> if by_ref then "*" ^ expr else expr
  | TString -> expr ^ ".clone()"
  (* The older version's value is a value of the base (see
     [Migration_chain.frozen]) *)
  | TNamed n ->
      Rust_expr.wrap_named n (convert_carried ~old_prefix ~new_prefix ~by_ref n.named_base expr)
  | TEnum e -> Printf.sprintf "%s%s::from_name(%s.name()).unwrap()" new_prefix e expr
  | TRef a -> Printf.sprintf "%s%s::from_name(%s.name()).unwrap()" new_prefix (status_enum a) expr
  | TState _ -> Printf.sprintf "%sStatus::from_name(%s.name()).unwrap()" new_prefix expr
  | TSet t ->
      if needs_conv t then
        Printf.sprintf "%s.iter().map(|x| %s).collect()" expr
          (convert_carried ~old_prefix ~new_prefix ~by_ref:true t "x")
      else expr ^ ".clone()"
  | TMap (TEnum e, v) ->
      let inner = Printf.sprintf "%s[%s%s::from_name(k.name()).unwrap()]" expr old_prefix e in
      Printf.sprintf "%s%s::from_fn(|k| %s)" new_prefix (total_map e)
        (convert_carried ~old_prefix ~new_prefix ~by_ref:false v inner)
  | TMap (k, v) ->
      if needs_conv k || needs_conv v then
        Printf.sprintf "%s.iter().map(|(k, v)| (%s, %s)).collect()" expr
          (convert_carried ~old_prefix ~new_prefix ~by_ref:true k "k")
          (convert_carried ~old_prefix ~new_prefix ~by_ref:true v "v")
      else expr ^ ".clone()"

let rust_empty_value = function
  | TSet _ -> "Vec::new()"
  | TMap _ -> "std::collections::BTreeMap::new()"
  | (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _) as ty ->
      invalid_arg ("Rust.rust_empty_value: not a collection: " ^ string_of_ty ty)

type chain = {
  model : model;
  hops : Migration_chain.hop list;
  host_methods : Migration_chain.host_method list;
}

let chain_of ~model ~migrations =
  let hops = Migration_chain.frozen migrations in
  { model; hops; host_methods = Migration_chain.host_methods hops }

let hop_uses_host chain (h : Migration_chain.hop) =
  List.exists
    (fun (m : Migration_chain.host_method) -> m.hop_old_version = Migration_chain.old_version h)
    chain.host_methods

let is_last chain idx = idx = List.length chain.hops - 1

let target_struct chain idx (h : Migration_chain.hop) =
  if is_last chain idx then chain.model.domain ^ "State"
  else Printf.sprintf "v%d::State" (Migration_chain.new_version h)

let target_prefix chain idx (h : Migration_chain.hop) =
  if is_last chain idx then "" else Printf.sprintf "v%d::" (Migration_chain.new_version h)

let host_param = ", host: &impl MigrationHost"

let frozen_state (old : model) =
  let fields =
    if has_payloads old then entity_fields old
    else List.filter (fun (f, _) -> f <> old.state_field) old.fields
  in
  Layout.concat
    [
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces "pub struct State {"
        (Layout.concat
           ((if has_payloads old then [ Layout.linef "pub payload: %s," (payload_enum old) ]
             else [ Layout.line "pub status: Status," ])
           @ List.map (fun (f, ty) -> Layout.linef "pub %s: %s," f (rust_ty ty)) fields));
      Layout.blank;
      Layout.when_ (has_payloads old) (fun () ->
          Layout.concat
            [
              braces "impl State {"
                (Layout.concat
                   [
                     docs [ "The current status." ];
                     braces "pub fn status(&self) -> Status {" (Layout.line "self.payload.status()");
                   ]);
              Layout.blank;
            ]);
    ]

let frozen_raw (old : model) =
  let non_state = List.filter (fun (f, _) -> f <> old.state_field) old.fields in
  Layout.concat
    [
      Layout.line "#[derive(Debug, Clone, Default, PartialEq, Eq)]";
      braces "pub struct Raw {"
        (Layout.concat
           (Layout.linef "pub %s: Option<String>," old.state_field
           :: List.map (fun (f, ty) -> Layout.linef "pub %s: Option<%s>," f (raw_ty ty)) non_state));
      Layout.blank;
    ]

let frozen_module (h : Migration_chain.hop) =
  let v = Migration_chain.old_version h in
  let old = h.old_model in
  Layout.concat
    [
      docs [ Printf.sprintf "Frozen version %d types for migrating persisted records." v ];
      Layout.line "#[allow(dead_code)]";
      braces
        (Printf.sprintf "pub mod v%d {" v)
        (Layout.concat
           [
             Layout.linef "use super::{RestoreError, Spec%s};"
               (if model_uses_require_field old then ", require_field" else "");
             Layout.blank;
             textf
               {|pub const SPEC: Spec = Spec {
    name: %s,
    version: %d,
    hash: %s,
};
|}
               (string_lit old.domain) v
               (string_lit (Migration_chain.old_hash h));
             Layout.blank;
             status_enum_decl "Status" old.states;
             Layout.concat
               (List.map
                  (fun (sub : sub_machine) ->
                    status_enum_decl (status_enum sub.sub_alias) sub.sub_states)
                  old.sub_machines);
             Layout.concat (List.map enum_decl old.enums);
             Layout.when_ (has_payloads old) (fun () -> payload_enum_decl old);
             frozen_state old;
             frozen_raw old;
             braces
               "pub(crate) fn parse_raw(raw_state: Raw, errors: &mut Vec<RestoreError>) -> \
                Option<State> {"
               (parse_raw_body ~state_struct:"State" ~model:old);
           ]);
      Layout.blank;
    ]

let host_trait chain =
  let method_ (m : Migration_chain.host_method) =
    let prefix =
      match
        List.find_index (fun h -> Migration_chain.old_version h = m.hop_old_version) chain.hops
      with
      | Some idx -> target_prefix chain idx (List.nth chain.hops idx)
      | None -> ""
    in
    Layout.linef "fn %s(&self, old: &v%d::State) -> %s;" m.method_name m.hop_old_version
      (rust_ty_in ~prefix m.field_ty)
  in
  Layout.concat
    [
      docs [ "Host-computed values required when migrating older persisted records." ];
      braces "pub trait MigrationHost {" (Layout.concat (List.map method_ chain.host_methods));
      Layout.blank;
    ]

type hop_context = {
  hop : Migration_chain.hop;
  old_prefix : string;
  new_prefix : string;
  target : string;
}

let hop_context chain idx (h : Migration_chain.hop) =
  {
    hop = h;
    old_prefix = Printf.sprintf "v%d::" (Migration_chain.old_version h);
    new_prefix = target_prefix chain idx h;
    target = target_struct chain idx h;
  }

(* The host checks of a clause: each host-computed field meets its predicate *)
let host_checks chain ctx (c : Ears.Migration_plan.clause) =
  let hosts =
    List.filter_map
      (fun (f, src) ->
        match src with
        | Ears.Migration_plan.Host p -> Some (f, p)
        | Carried | Computed _ | Empty | Unset -> None)
      c.fields
  in
  let check (f, p) =
    let meth =
      Migration_chain.method_for chain.host_methods
        ~old_version:(Migration_chain.old_version ctx.hop)
        ~field:f
    in
    let not_holds =
      Rust_expr.emit_expr_with ~prefix:ctx.old_prefix
        ~param_var:(fun _ -> "h_" ^ f)
        ~model:ctx.hop.old_model ~params:[ f ] (Not p)
    in
    Layout.concat
      [
        Layout.linef "let h_%s = host.%s(state);" f meth;
        braces
          (Printf.sprintf "if %s {" not_holds)
          (Layout.linef "errors.push(RestoreError::HostContract { field: %s, clause: %s });"
             (string_lit f) (string_lit c.id));
      ]
  in
  Layout.when_ (hosts <> []) (fun () ->
      Layout.concat
        [
          Layout.line "let mut errors = Vec::new();";
          Layout.concat (List.map check hosts);
          braces "if !errors.is_empty() {" (Layout.line "return Err(errors);");
        ])

(* The value a migrated field takes in the new version *)
let migrated_value ctx (c : Ears.Migration_plan.clause) (f, src) =
  let h = ctx.hop in
  let ty =
    match List.assoc_opt f h.new_model.fields with
    | Some t -> t
    | None -> invalid_arg ("Rust.emit_migrations: unknown field " ^ f)
  in
  match src with
  | Ears.Migration_plan.Carried when is_payload_field h.old_model f ->
      Rust_payload.payload_match ~prefix:ctx.old_prefix ~model:h.old_model ~state:"state" f
        ~some:
          (convert_carried ~old_prefix:ctx.old_prefix ~new_prefix:ctx.new_prefix ~by_ref:true ty)
        ~none:(Printf.sprintf "unreachable!(\"%s is carried only from its states\")" f)
  | Ears.Migration_plan.Carried ->
      convert_carried ~old_prefix:ctx.old_prefix ~new_prefix:ctx.new_prefix ~by_ref:false ty
        ("state." ^ f)
  | Computed e ->
      Rust_expr.owned_value_with ~prefix:ctx.old_prefix
        ~param_var:(fun v -> v)
        ~model:h.old_model ~params:[] (Some ty) e
  | Host _ -> "h_" ^ f
  | Empty -> rust_empty_value ty
  | Unset -> invalid_arg (Printf.sprintf "Rust.emit_migrations: unset field %s in %s" f c.id)

let clause_result ctx (c : Ears.Migration_plan.clause) =
  let h = ctx.hop in
  let payload_fields, flat_fields =
    List.partition (fun (f, _) -> is_payload_field h.new_model f) c.fields
  in
  let flat = List.map (fun ((f, _) as field) -> (f, migrated_value ctx c field)) flat_fields in
  let payload =
    List.map (fun ((f, _) as field) -> (f, migrated_value ctx c field)) payload_fields
  in
  braces ~footer:"));" "return Ok(("
    (Layout.concat
       [
         braces ~footer:"},"
           (Printf.sprintf "%s {" ctx.target)
           (Layout.concat
              ((if has_payloads h.new_model then []
                else [ Layout.linef "status: %sStatus::%s," ctx.new_prefix c.target ])
              @ List.map (fun (f, rhs) -> Layout.linef "%s: %s," f rhs) flat
              @
              if has_payloads h.new_model then
                [
                  Layout.linef "payload: %s,"
                    (payload_variant ~prefix:ctx.new_prefix ~model:h.new_model c.target payload);
                ]
              else []));
         Layout.linef "%s," (string_lit c.id);
       ])

let clause chain ctx (c : Ears.Migration_plan.clause) =
  let body = Layout.concat [ host_checks chain ctx c; clause_result ctx c ] in
  match c.guard with
  | None -> body
  | Some g ->
      braces
        (Printf.sprintf "if %s {"
           (Rust_expr.emit_expr_with ~prefix:ctx.old_prefix
              ~param_var:(fun v -> v)
              ~model:ctx.hop.old_model ~params:[] g))
        body

let state_arm chain ctx s =
  let clauses = Ears.Migration_plan.clauses_of ctx.hop.plan s in
  let has_unguarded =
    List.exists (fun (c : Ears.Migration_plan.clause) -> Option.is_none c.guard) clauses
  in
  braces
    (Printf.sprintf "v%d::Status::%s => {" (Migration_chain.old_version ctx.hop) s)
    (Layout.concat
       (List.map (clause chain ctx) clauses
       @
       if has_unguarded then []
       else
         [
           Layout.linef "Err(vec![RestoreError::UnknownState { tag: %s.name().to_string() }])"
             (status_of ~model:ctx.hop.old_model "state");
         ]))

let step_function chain idx (h : Migration_chain.hop) =
  let ctx = hop_context chain idx h in
  let v_old = Migration_chain.old_version h and v_new = Migration_chain.new_version h in
  Layout.concat
    [
      braces
        (Printf.sprintf
           "fn step_v%d_to_v%d(state: &v%d::State%s) -> Result<(%s, &'static str), \
            Vec<RestoreError>> {"
           v_old v_new v_old
           (if hop_uses_host chain h then host_param else "")
           ctx.target)
        (braces
           (Printf.sprintf "match %s {" (status_of ~model:h.old_model "state"))
           (Layout.concat (List.map (state_arm chain ctx) h.old_model.states)));
      Layout.blank;
    ]

let migrate_from chain start_idx (h : Migration_chain.hop) =
  let tail = List.filteri (fun i _ -> i >= start_idx) chain.hops in
  let call step_i (h' : Migration_chain.hop) =
    let prev = if step_i = 0 then "old" else Printf.sprintf "&s_%d" (step_i - 1) in
    Layout.concat
      [
        Layout.linef "let (s_%d, c_%d) = step_v%d_to_v%d(%s%s)?;" step_i step_i
          (Migration_chain.old_version h') (Migration_chain.new_version h') prev
          (if hop_uses_host chain h' then ", host" else "");
        Layout.linef "migrated.push(c_%d);" step_i;
      ]
  in
  let last_var = Printf.sprintf "s_%d" (List.length tail - 1) in
  let model = chain.model in
  let v = Migration_chain.old_version h in
  Layout.concat
    [
      docs
        [
          Printf.sprintf "Migrate a version %d state to version %d and re-check invariants." v
            model.identity.version;
        ];
      braces
        (Printf.sprintf
           "pub fn migrate_from_v%d(old: &v%d::State%s%s) -> Result<Restored, Vec<RestoreError>> {"
           v v
           (if List.exists (hop_uses_host chain) tail then host_param else "")
           (context_param ~model ~reads:true ~calls:true))
        (Layout.concat
           ([ Layout.line "let mut migrated = Vec::new();" ]
           @ List.mapi call tail
           @ [
               Layout.linef "let violations = invariant_errors(&%s%s);" last_var (context_arg model);
               if_else "violations.is_empty()"
                 (Layout.linef "Ok(Restored { state: %s, migrated })" last_var)
                 (Layout.line "Err(violations)");
             ]));
      Layout.blank;
    ]

let layout ~(model : model) ~(migrations : Migration_chain.hop list) =
  let chain = chain_of ~model ~migrations in
  Layout.concat
    (List.map frozen_module chain.hops
    @ [ Layout.when_ (chain.host_methods <> []) (fun () -> host_trait chain) ]
    @ List.mapi (step_function chain) chain.hops
    @ List.mapi (migrate_from chain) chain.hops)
