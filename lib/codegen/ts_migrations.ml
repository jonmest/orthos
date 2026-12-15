open Ears.Ast
open Model.Ir
open Ts_syntax
open Ts_names
module L = Layout

let empty_value = function
  | TSet _ -> "[]"
  | TMap _ -> "{}"
  | (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _) as ty ->
      invalid_arg ("Ts.empty_value: not a collection: " ^ string_of_ty ty)

(* The hops of a core's migration chain, with what each needs from the host *)
type chain = {
  model : model;
  mode : mode;
  hops : Migration_chain.hop list;
  host_methods : Migration_chain.host_method list;
}

let chain ~mode ~model ~migrations =
  let hops = Migration_chain.frozen migrations in
  { model; mode; hops; host_methods = Migration_chain.host_methods hops }

let hop_uses_host chain (h : Migration_chain.hop) =
  List.exists
    (fun (m : Migration_chain.host_method) -> m.hop_old_version = Migration_chain.old_version h)
    chain.host_methods

let uses_host chain hops = List.exists (hop_uses_host chain) hops
let has_host chain = chain.host_methods <> []

(* The hops from [start] on, which migrate a record of an older version *)
let tail chain start = List.filteri (fun i _ -> i >= start) chain.hops
let status_union values = String.concat " | " (List.map string_lit values)

let frozen_state_variant ~mode (old : model) state =
  let non_state = List.filter (fun (f, _) -> f <> old.state_field) old.fields in
  let fields = if has_payloads old then fields_in old state else non_state in
  let field (name, ty) =
    Printf.sprintf "; readonly %s: %s" (ts_field ~mode name) (ts_ty ~mode ty)
  in
  L.linef "| { readonly tag: %S%s }" state (String.concat "" (List.map field fields))

let frozen_namespace ~mode version (old : model) =
  L.concat
    [
      L.linef "export namespace V%d {" version;
      L.indent ~by:2
        (L.concat
           (List.map
              (fun (sub : sub_machine) ->
                L.linef "export type %s = %s;" (status_type sub.sub_alias)
                  (status_union sub.sub_states))
              old.sub_machines
           @ List.map
               (fun (e : enum_decl) ->
                 L.linef "export type %s = %s;" e.enum_name (status_union e.enum_values))
               old.enums
           @ [
               L.line "export type State =";
               L.indent ~by:2 (L.concat (List.map (frozen_state_variant ~mode old) old.states));
               L.line ";";
             ]));
      L.line "}";
      L.blank;
    ]

(* The spec identity and types of a frozen version, and its parser *)
let frozen_version ~mode (h : Migration_chain.hop) =
  let v = Migration_chain.old_version h in
  let old = h.old_model in
  L.concat
    [
      L.linef "/** Frozen version %d spec identity and types for migrating persisted records. */" v;
      L.text
        (Printf.sprintf
           {|export const V%d = {
  SPEC: { name: %s, version: %d, hash: %s } as const,
} as const;|}
           v (string_lit old.domain) v
           (string_lit (Migration_chain.old_hash h)));
      frozen_namespace ~mode v old;
      Ts_parsers.parse_state ~mode ~fn_name:(Printf.sprintf "parseV%d" v)
        ~state_type:(Printf.sprintf "V%d.State" v) ~model:old;
    ]

let hop_count chain = List.length chain.hops

(* The prefix of the type names of the version a hop migrates to: the last
   hop migrates to the core's own version *)
let target_prefix chain idx (h : Migration_chain.hop) =
  if idx = hop_count chain - 1 then "" else Printf.sprintf "V%d." (Migration_chain.new_version h)

let target_type chain idx (h : Migration_chain.hop) =
  if idx = hop_count chain - 1 then chain.model.domain ^ "State"
  else Printf.sprintf "V%d.State" (Migration_chain.new_version h)

let host_member chain (m : Migration_chain.host_method) =
  let prefix =
    match
      List.find_index (fun h -> Migration_chain.old_version h = m.hop_old_version) chain.hops
    with
    | Some idx -> target_prefix chain idx (List.nth chain.hops idx)
    | None -> ""
  in
  L.linef "readonly %s: (old: V%d.State) => %s;" m.method_name m.hop_old_version
    (ts_ty_in ~mode:chain.mode ~prefix m.field_ty)

let migration_host chain =
  L.when_ (has_host chain) (fun () ->
      L.concat
        [
          L.line "/** Host-computed values required when migrating older persisted records. */";
          L.line "export type MigrationHost = {";
          L.indent ~by:2 (L.concat (List.map (host_member chain) chain.host_methods));
          L.line "};";
          L.blank;
        ])

(* The host computes some fields of a clause: each value must satisfy the
   contract of its field before the state is built *)
let host_contract chain ~old_version (h : Migration_chain.hop) (c : Ears.Migration_plan.clause)
    hosts =
  let check (f, p) =
    let meth = Migration_chain.method_for chain.host_methods ~old_version ~field:f in
    let holds =
      Ts_expr.emit_expr_with ~mode:chain.mode
        ~param_var:(fun _ -> "host_" ^ f)
        ~model:h.old_model ~params:[ f ] p
    in
    L.concat
      [
        L.linef "const host_%s = host.%s(state);" f meth;
        block (L.linef "if (!(%s)) {" holds)
          (L.linef "errors.push({ kind: \"host-contract\", field: %s, clause: %s });" (string_lit f)
             (string_lit c.id));
      ]
  in
  L.concat
    [
      L.line "const errors: RestoreError[] = [];";
      L.concat (List.map check hosts);
      L.line "if (errors.length > 0) return { ok: false, errors };";
    ]

let field_init ~mode (h : Migration_chain.hop) (c : Ears.Migration_plan.clause) (f, src) =
  let to_field e s =
    Ts_expr.to_slot ~model:h.old_model ~param_tys:[] (List.assoc_opt f h.new_model.fields) e s
  in
  let rhs =
    match src with
    | Ears.Migration_plan.Carried -> to_field (Var f) ("state." ^ ts_field ~mode f)
    | Computed e -> to_field e (Ts_expr.emit_expr ~mode ~model:h.old_model ~params:[] e)
    | Host _ -> "host_" ^ f
    | Empty -> (
        match List.assoc_opt f h.new_model.fields with
        | Some t -> empty_value t
        | None -> invalid_arg ("Ts.emit_migrations: unknown field " ^ f))
    | Unset -> invalid_arg (Printf.sprintf "Ts.emit_migrations: unset field %s in %s" f c.id)
  in
  Printf.sprintf "%s: %s" (ts_field ~mode f) rhs

let clause_body chain ~old_version ~tgt_type (h : Migration_chain.hop)
    (c : Ears.Migration_plan.clause) =
  let hosts =
    List.filter_map
      (fun (f, src) ->
        match src with
        | Ears.Migration_plan.Host p -> Some (f, p)
        | Carried | Computed _ | Empty | Unset -> None)
      c.fields
  in
  let state_fields =
    Printf.sprintf "tag: %s" (string_lit c.target)
    :: List.map (field_init ~mode:chain.mode h c) c.fields
  in
  L.concat
    [
      L.when_ (hosts <> []) (fun () -> host_contract chain ~old_version h c hosts);
      L.line "return {";
      L.indent ~by:2
        (L.concat
           [
             L.line "ok: true,";
             L.linef "state: { %s } as unknown as %s," (String.concat ", " state_fields) tgt_type;
             L.linef "clause: %s," (string_lit c.id);
           ]);
      L.line "};";
    ]

let unknown_state =
  L.line {|return { ok: false, errors: [{ kind: "unknown-state", tag: status }] };|}

let state_case chain ~old_version ~tgt_type ~narrows (h : Migration_chain.hop) s =
  let clauses = Ears.Migration_plan.clauses_of h.plan s in
  let has_unguarded =
    List.exists (fun (c : Ears.Migration_plan.clause) -> Option.is_none c.guard) clauses
  in
  let clause (c : Ears.Migration_plan.clause) =
    let body = clause_body chain ~old_version ~tgt_type h c in
    match c.guard with
    | Some g ->
        block
          (L.linef "if (%s) {" (Ts_expr.emit_expr ~mode:chain.mode ~model:h.old_model ~params:[] g))
          body
    | None -> body
  in
  L.concat
    [
      L.linef "case %s: {" (string_lit s);
      L.indent ~by:2
        (L.concat
           [
             L.when_ narrows (fun () ->
                 L.linef "const state = rawState as Extract<V%d.State, { readonly tag: %s }>;"
                   old_version (string_lit s));
             L.concat (List.map clause clauses);
             L.when_ (not has_unguarded) (fun () -> unknown_state);
           ]);
      L.line "}";
    ]

(* One hop's function, from a state of the older version to one of the next *)
let step_fn chain idx (h : Migration_chain.hop) =
  let old_version = Migration_chain.old_version h and new_version = Migration_chain.new_version h in
  let tgt_type = target_type chain idx h in
  let uses_host = hop_uses_host chain h in
  (* With payloads, each case narrows the state to its status *)
  let narrows = has_payloads h.old_model in
  let param = if narrows then "rawState" else "state" in
  L.concat
    [
      L.linef "function stepV%dToV%d(" old_version new_version;
      L.indent ~by:2
        (L.concat
           [
             L.linef "%s: V%d.State%s" param old_version (if uses_host then "," else "");
             L.when_ uses_host (fun () -> L.line "host: MigrationHost,");
           ]);
      L.linef
        "): { readonly ok: true; readonly state: %s; readonly clause: string } | { readonly ok: \
         false; readonly errors: readonly RestoreError[] } {"
        tgt_type;
      L.indent ~by:2
        (L.concat
           [
             L.linef "const status: string = %s.tag;" param;
             L.line "switch (status) {";
             L.indent ~by:2
               (L.concat
                  (List.map (state_case chain ~old_version ~tgt_type ~narrows h) h.old_model.states
                  @ [ L.line "default:"; L.indent ~by:2 unknown_state ]));
             L.line "}";
           ]);
      L.line "}";
      L.blank;
    ]

let migrate_from chain start (h : Migration_chain.hop) =
  let model = chain.model in
  let v = Migration_chain.old_version h in
  let hops = tail chain start in
  let step_call i (h' : Migration_chain.hop) =
    let prev = if i = 0 then "old" else Printf.sprintf "step%d.state" (i - 1) in
    L.concat
      [
        L.linef "const step%d = stepV%dToV%d(%s%s);" i (Migration_chain.old_version h')
          (Migration_chain.new_version h') prev
          (if hop_uses_host chain h' then ", host" else "");
        L.linef "if (!step%d.ok) return { ok: false, errors: step%d.errors };" i i;
        L.linef "migrated.push(step%d.clause);" i;
      ]
  in
  let last_state = Printf.sprintf "step%d.state" (List.length hops - 1) in
  L.concat
    [
      L.linef "/** Migrate a version %d state to version %d and re-check invariants. */" v
        model.identity.version;
      L.linef "export function migrateFromV%d(old: V%d.State%s%s): RestoreResult {" v v
        (if uses_host chain hops then ", host: MigrationHost" else "")
        (context_param model);
      L.indent ~by:2
        (L.concat
           [
             L.line "const migrated: string[] = [];";
             L.blank;
             L.concat (List.mapi step_call hops);
             L.blank;
             L.linef "const violations = invariantErrors(%s%s);" last_state (context_arg model);
             L.line "return violations.length === 0";
             L.linef "  ? { ok: true, state: %s, migrated }" last_state;
             L.line "  : { ok: false, errors: violations };";
           ]);
      L.line "}";
      L.blank;
    ]

let section chain =
  L.concat
    (List.map (frozen_version ~mode:chain.mode) chain.hops
    @ [ migration_host chain ]
    @ List.mapi (step_fn chain) chain.hops
    @ List.mapi (migrate_from chain) chain.hops)
