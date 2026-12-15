open Ears.Ast
open Model.Ir
open Ts_syntax
open Ts_names
module L = Layout

(* An Int is persisted as its decimal string: JSON numbers lose precision
   past 2^53 *)
let rec encodes_as_is = function
  | TInt -> false
  | TBool | TString | TState _ | TRef _ | TEnum _ -> true
  | TNamed n -> encodes_as_is n.named_base
  | TSet t | TMap (_, t) -> encodes_as_is t

(* The persisted form of [e], a value of type [ty]; [depth] names the
   bound variables of nested collections apart *)
let rec encode_value ~depth ty e =
  if encodes_as_is ty then e
  else
    match ty with
    | TInt -> Printf.sprintf "String(%s)" e
    | TNamed n -> encode_value ~depth n.named_base e
    | TSet t ->
        let x = if depth = 0 then "item" else Printf.sprintf "item%d" depth in
        Printf.sprintf "%s.map((%s) => %s)" e x (encode_value ~depth:(depth + 1) t x)
    | TMap (_, t) ->
        let k = if depth = 0 then "key" else Printf.sprintf "key%d" depth
        and x = if depth = 0 then "item" else Printf.sprintf "item%d" depth in
        Printf.sprintf "Object.fromEntries(Object.entries(%s).map(([%s, %s]) => [%s, %s]))" e k x k
          (encode_value ~depth:(depth + 1) t x)
    | TBool | TString | TState _ | TRef _ | TEnum _ -> e

let types ~(model : model) (identity : identity) =
  L.concat
    [
      L.line "/** The spec this core was generated from. A persisted record carries it. */";
      L.linef "export const SPEC = { name: %s, version: %d, hash: %s } as const;"
        (string_lit model.domain) identity.version (string_lit identity.hash);
      L.blank;
      L.text
        (Printf.sprintf
           {|/**
 * A persisted %s: what `encode` writes and `restore` reads. In `state`,
 * Ints are decimal strings, Sets arrays and Maps objects.
 */
export type Persisted = {
  readonly spec: %s;
  readonly version: number;
  readonly hash: string;
  readonly state: unknown;
};
|}
           model.entity_name (string_lit model.domain));
      L.blank;
      union_type "RestoreResult"
        (List.map variant
           [
             Printf.sprintf
               "{ readonly ok: true; readonly state: %s; readonly migrated: readonly string[] }"
               (model.domain ^ "State");
             "{ readonly ok: false; readonly errors: readonly RestoreError[] }";
           ]);
      L.blank;
    ]

let encode_fn ~mode ~(model : model) =
  let fields = List.filter (fun (f, _) -> f <> model.state_field) model.fields in
  let encoded (f, ty) =
    L.linef "%s: %s," f (encode_value ~depth:0 ty ("state." ^ ts_field ~mode f))
  in
  L.concat
    [
      L.line "/** The persisted record of a state, for `restore` to read back. */";
      L.linef "export function encode(state: %sState): Persisted {" model.domain;
      L.indent ~by:2
        (L.concat
           [
             L.line "return {";
             L.indent ~by:2
               (L.concat
                  [
                    L.line "spec: SPEC.name,";
                    L.line "version: SPEC.version,";
                    L.line "hash: SPEC.hash,";
                    L.line "state: {";
                    L.indent ~by:2
                      (L.concat
                         [
                           L.linef "%s: state.tag," model.state_field;
                           L.concat
                             (List.map encoded
                                (if has_payloads model then entity_fields model else fields));
                           L.when_ (has_payloads model) (fun () ->
                               L.line "...encodePayload(state),");
                         ]);
                    L.line "},";
                  ]);
             L.line "};";
           ]);
      L.line "}";
      L.blank;
    ]

let encode_payload_fn ~mode ~(model : model) =
  let case (st, fs) =
    let encoded (f, ty) =
      Printf.sprintf "%s: %s" f (encode_value ~depth:0 ty ("state." ^ ts_field ~mode f))
    in
    L.concat
      [
        L.linef "case %s:" (string_lit st);
        L.indent ~by:2 (L.linef "return { %s };" (String.concat ", " (List.map encoded fs)));
      ]
  in
  L.concat
    [
      L.line "/** The persisted fields of the state's payload: those of its status. */";
      L.linef "function encodePayload(state: %sState): Record<string, unknown> {" model.domain;
      L.indent ~by:2
        (L.concat
           [
             L.line "switch (state.tag) {";
             L.indent ~by:2
               (L.concat
                  (List.map case model.payloads @ [ L.line "default:"; L.line "  return {};" ]));
             L.line "}";
           ]);
      L.line "}";
      L.blank;
    ]

(* The check of a record's hash against the spec identity [spec] *)
let hash_check spec =
  L.text
    (Printf.sprintf
       {|if (!hasOwn(raw, "hash")) {
  errors.push({ kind: "missing-field", field: "hash" });
} else {
  const hash = raw["hash"];
  if (typeof hash !== "string") {
    badField("hash", "String", errors);
  } else if (hash !== %s.hash) {
    errors.push({ kind: "hash-mismatch", version: %s.version, hash });
  }
}|}
       spec spec)

(* What [restore] does with the version of a record: the current one, or one
   a migration reads *)
let version_check chain =
  let branch spec =
    L.concat
      [ L.linef "} else if (version === %s.version) {" spec; L.indent ~by:2 (hash_check spec) ]
  in
  let frozen (h : Migration_chain.hop) =
    branch (Printf.sprintf "V%d.SPEC" (Migration_chain.old_version h))
  in
  L.concat
    [
      L.line "const version = raw[\"version\"];";
      L.line "if (!hasOwn(raw, \"version\")) {";
      L.line "  errors.push({ kind: \"missing-field\", field: \"version\" });";
      branch "SPEC";
      L.concat (List.map frozen chain.Ts_migrations.hops);
      L.line "} else {";
      L.line "  errors.push({ kind: \"unknown-version\", version });";
      L.line "}";
    ]

(* A record of a frozen version is parsed as that version and migrated *)
let migrate_branch chain start (h : Migration_chain.hop) =
  let v = Migration_chain.old_version h in
  let host =
    if Ts_migrations.uses_host chain (Ts_migrations.tail chain start) then ", host" else ""
  in
  L.concat
    [
      L.linef "if (version === V%d.SPEC.version) {" v;
      L.indent ~by:2
        (L.concat
           [
             L.linef "const oldState = parseV%d(record, errors);" v;
             L.text
               {|if (errors.length > 0 || oldState === undefined) {
  return { ok: false, errors };
}|};
             L.linef "return migrateFromV%d(oldState%s%s);" v host
               (context_arg chain.Ts_migrations.model);
           ]);
      L.line "}";
      L.blank;
    ]

let restore_doc ~has_migrations =
  L.text
    (Printf.sprintf
       {|/**
 * The state a persisted record holds, or every error in it: a record
 * of another spec, version or hash, an unknown state, a missing or
 * ill-typed field, or a violated invariant. `migrated` lists the
%s
 */|}
       (if has_migrations then " * migration clauses applied."
        else " * migration clauses applied: none, as this core reads only its own\n * version."))

let restore_fn ~(model : model) chain =
  let host = if Ts_migrations.has_host chain then ", host: MigrationHost" else "" in
  let body =
    L.concat
      [
        L.text
          (Printf.sprintf
             {|if (!isRecord(raw)) {
  return { ok: false, errors: [{ kind: "bad-field", field: "", expected: %s }] };
}

const errors: RestoreError[] = [];

if (!hasOwn(raw, "spec")) {
  errors.push({ kind: "missing-field", field: "spec" });
} else if (raw["spec"] !== SPEC.name) {
  badField("spec", %s, errors);
}
|}
             (string_lit ("a persisted " ^ model.domain))
             (string_lit (string_lit model.domain)));
        L.blank;
        version_check chain;
        L.blank;
        L.text
          (Printf.sprintf
             {|const record = raw["state"];
if (!hasOwn(raw, "state")) {
  errors.push({ kind: "missing-field", field: "state" });
} else if (!isRecord(record)) {
  badField("state", %s, errors);
}

if (errors.length > 0 || !isRecord(record)) {
  return { ok: false, errors };
}
|}
             (string_lit (model.entity_name ^ " fields")));
        L.blank;
        L.concat (List.mapi (migrate_branch chain) chain.Ts_migrations.hops);
        L.text
          (Printf.sprintf
             {|const state = parseCurrentState(record, errors);
if (errors.length > 0 || state === undefined) {
  return { ok: false, errors };
}

const violations = invariantErrors(state%s);
return violations.length === 0
  ? { ok: true, state, migrated: [] }
  : { ok: false, errors: violations };|}
             (context_arg model));
      ]
  in
  L.concat
    [
      restore_doc ~has_migrations:(chain.Ts_migrations.hops <> []);
      L.linef "export function restore(raw: unknown%s%s): RestoreResult {" host
        (context_param model);
      L.indent ~by:2 body;
      L.line "}";
      L.blank;
    ]

let fns ~mode ~(model : model) ~migrations =
  let chain = Ts_migrations.chain ~mode ~model ~migrations in
  let state_type = model.domain ^ "State" in
  L.concat
    [
      encode_fn ~mode ~model;
      L.when_ (has_payloads model) (fun () -> encode_payload_fn ~mode ~model);
      L.when_ (migrations <> []) (fun () -> Ts_migrations.section chain);
      restore_fn ~model chain;
      Ts_parsers.parse_state ~mode ~fn_name:"parseCurrentState" ~state_type ~model;
    ]

(* Parsing and persistence: [parseEvent], then [encode] and [restore], then
   the validators they use. *)
let section ~mode ~(migrations : Migration_chain.hop list) ~(model : model) =
  let grouped_events = rules_by_event model.event_rules in
  let ev_param_tys =
    List.concat_map (fun (_, ts) -> List.map snd (List.hd ts).params) grouped_events
  in
  let persist_tys =
    List.filter_map (fun (f, ty) -> if f = model.state_field then None else Some ty) model.fields
    @ List.concat_map
        (fun (h : Migration_chain.hop) ->
          List.filter_map
            (fun (f, ty) -> if f = h.old_model.state_field then None else Some ty)
            h.old_model.fields)
        migrations
    @ List.map (fun (c : config_decl) -> c.config_ty) model.configs
  in
  let parsers =
    Ts_parser_runtime.helpers
      ~uses:(Ts_uses.of_types (ev_param_tys @ persist_tys))
      ~persist_uses:(Ts_uses.of_types persist_tys) ~ev_uses:(Ts_uses.of_types ev_param_tys)
      ~has_named:(model.types <> [])
  in
  L.concat
    [
      Ts_parse_event.parse_event_fn ~mode ~model;
      fns ~mode ~model ~migrations;
      Ts_parser_runtime.runtime ~mode parsers;
    ]
