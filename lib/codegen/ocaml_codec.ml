open Ears.Ast
open Model.Ir
open Ocaml_syntax
open Ocaml_payload
open Layout

(* --- Encoding a state --- *)

(* The value is its own raw form *)
let rec raw_as_is = function
  | TInt | TBool | TString -> true
  | TState _ | TRef _ | TEnum _ | TNamed _ -> false
  | TMap (TEnum _, _) -> false
  | TSet t -> raw_as_is t
  | TMap (k, v) -> raw_as_is k && raw_as_is v

(* The raw form of [e], a value of type [ty] *)
let rec encode_value ~depth ty e =
  let x = Printf.sprintf "x%d" depth and k = Printf.sprintf "k%d" depth in
  if raw_as_is ty then e
  else
    match ty with
    | TState _ | TRef _ | TEnum _ -> Printf.sprintf "%s %s" (fst (Option.get (naming ty))) e
    | TNamed n -> Printf.sprintf "(%s : %s.t :> %s)" e n.named_name (ocaml_ty (erase n.named_base))
    | TSet t ->
        Printf.sprintf "List.map (fun %s -> %s) %s" x (encode_value ~depth:(depth + 1) t x) e
    | TMap (TEnum en, v) ->
        Printf.sprintf "List.map (fun %s -> (%s.name %s, %s)) %s.all" k en k
          (encode_value ~depth:(depth + 1) v (Printf.sprintf "(%s.get %s %s)" en e k))
          en
    | TMap (kt, v) ->
        Printf.sprintf "List.map (fun (%s, %s) -> (%s, %s)) %s" k x
          (encode_value ~depth:(depth + 1) kt k)
          (encode_value ~depth:(depth + 1) v x)
          e
    | TInt | TBool | TString -> e

let encoded_field ~model (f, ty) =
  if is_payload_field model f then
    concat
      [
        linef "%s =" f;
        linef "  %s;"
          (payload_match ~prefix:"" ~model ~state:"state" f
             ~some:(fun f -> Printf.sprintf "Some (%s)" (encode_value ~depth:0 ty f))
             ~none:"None");
      ]
  else linef "%s = Some (%s);" f (encode_value ~depth:0 ty ("state." ^ f))

let raw_record ~(model : model) ~close =
  let fields = List.filter (fun (f, _) -> f <> model.state_field) model.fields in
  concat
    [
      line "{";
      indent ~by:2
        (concat
           [
             linef "Raw.%s = Some (status_name %s);" model.state_field
               (status_of ~prefix:"" ~model "state");
             concat (List.map (encoded_field ~model) fields);
           ]);
      line close;
    ]

let encode ~(model : model) ~has_migrations (identity : identity) =
  concat
    [
      line "(* The persisted record of a state, for [restore] to read back *)";
      line "let encode (state : state) : Persisted.t =";
      indent ~by:2
        (concat
           [
             line "{";
             indent ~by:2
               (concat
                  [
                    line "Persisted.spec = Some Spec.name;";
                    line "version = Some Spec.version;";
                    line "hash = Some Spec.hash;";
                    line "state =";
                    indent ~by:2
                      (if has_migrations then
                         concat
                           [
                             linef "Some (V%d" identity.version;
                             indent ~by:2 (raw_record ~model ~close:"});");
                           ]
                       else concat [ line "Some"; indent ~by:2 (raw_record ~model ~close:"};") ]);
                  ]);
             line "}";
           ]);
      blank;
    ]

(* --- The types of a persisted record --- *)

let raw_comment ~(model : model) =
  concat
    [
      linef "(* A persisted %s as storage holds it, before [restore] reads it: every"
        model.entity_name;
      line "   field optional, states and enum values by name, Maps as lists of";
      line "   pairs. *)";
    ]

let raw_state_type ~migrations (identity : identity) =
  concat
    [
      line "(* The raw persisted state of any supported version *)";
      line "type raw_state =";
      concat
        (List.map
           (fun h ->
             let v = Migration_chain.old_version h in
             linef "  | V%d of V%d.Raw.t" v v)
           migrations);
      linef "  | V%d of Raw.t" identity.version;
      blank;
    ]

let persisted_module ~has_migrations =
  concat
    [
      line "(* A persisted record: the spec it belongs to, and the state *)";
      line "module Persisted = struct";
      line "  type t = {";
      line "    spec : string option;";
      line "    version : int option;";
      line "    hash : string option;";
      linef "    state : %s option;" (if has_migrations then "raw_state" else "Raw.t");
      line "  }";
      line "end";
      blank;
    ]

(* --- Restoring a state --- *)

(* The checks of the spec, version and hash a record carries, which report rather than stop *)
let check_identity ~(model : model) ~migrations =
  let version_match v = Printf.sprintf "version = %s.Spec.version" v in
  concat
    [
      line "let errors = ref [] in";
      line "let report error = errors := error :: !errors in";
      line "(match raw.Persisted.spec with";
      line "| None -> report (Missing_field \"spec\")";
      line "| Some spec ->";
      line "    if spec <> Spec.name then";
      linef "      report (Bad_field { field = \"spec\"; expected = %S }));"
        (Printf.sprintf "%S" model.domain);
      line "(match (raw.Persisted.version, raw.Persisted.hash) with";
      line "| None, (Some _ | None) -> report (Missing_field \"version\")";
      linef "| Some version, None when version = Spec.version%s ->"
        (String.concat ""
           (List.map
              (fun h ->
                " || " ^ version_match (Printf.sprintf "V%d" (Migration_chain.old_version h)))
              migrations));
      line "    report (Missing_field \"hash\")";
      line "| Some version, Some hash when version = Spec.version ->";
      line "    if hash <> Spec.hash then report (Hash_mismatch { version; hash })";
      concat
        (List.map
           (fun h ->
             let v = Migration_chain.old_version h in
             concat
               [
                 linef "| Some version, Some hash when version = V%d.Spec.version ->" v;
                 linef "    if hash <> V%d.Spec.hash then report (Hash_mismatch { version; hash })"
                   v;
               ])
           migrations);
      line "| Some version, (Some _ | None) -> report (Unknown_version version));";
    ]

let current_arm ~model =
  concat
    [
      line "| Some state when !errors = [] ->";
      linef "    let violations = invariant_errors state%s in" (Ocaml_fns.context_arg model);
      line "    if violations = [] then Ok { Restored.state; migrated = [] } else Error violations";
      line "| Some _ | None -> Error (List.rev !errors))";
    ]

let version_mismatch =
  "Error [ Bad_field { field = \"state\"; expected = \"state matching version\" } ]"

let restore_arms ~(model : model) ~migrations (identity : identity) =
  let state_arm =
    concat
      [
        linef "| V%d raw_cur -> (" identity.version;
        indent ~by:4
          (concat
             [
               line "if raw.Persisted.version <> Some Spec.version then";
               linef "  %s" version_mismatch;
               line "else";
               indent ~by:2
                 (concat [ line "match parse_current_raw raw_cur report with"; current_arm ~model ]);
             ]);
      ]
  in
  let migrated_arm idx h =
    let v = Migration_chain.old_version h in
    concat
      [
        linef "| V%d raw_old -> (" v;
        indent ~by:4
          (concat
             [
               linef "if raw.Persisted.version <> Some V%d.Spec.version then" v;
               linef "  %s" version_mismatch;
               line "else";
               indent ~by:2
                 (concat
                    [
                      linef "match V%d.parse_raw raw_old report with" v;
                      linef "| Some old_state when !errors = [] -> migrate_from_v%d old_state%s%s" v
                        (if Ocaml_migrations.tail_uses_host migrations idx then " host" else "")
                        (Ocaml_fns.context_arg model);
                      line "| Some _ | None -> Error (List.rev !errors))";
                    ]);
             ]);
      ]
  in
  concat
    [
      line "| Some raw_state -> (";
      indent ~by:4
        (concat
           [ line "match raw_state with"; state_arm; concat (List.mapi migrated_arm migrations) ]);
      indent ~by:2 (line ")");
    ]

let restore ~(model : model) ~migrations (identity : identity) =
  let has_host = Migration_chain.host_methods migrations <> [] in
  concat
    [
      line "(* The state a persisted record holds, or every error in it: a record of";
      line "   another spec, version or hash, an unknown state, a missing or";
      line "   ill-typed field, or a violated invariant *)";
      linef "let restore (raw : Persisted.t)%s%s : (Restored.t, restore_error list) result ="
        (if has_host then " (host : Migration_host.t)" else "")
        (Ocaml_fns.context_param ~model ~reads:true ~calls:true);
      indent ~by:2
        (concat
           [
             check_identity ~model ~migrations;
             line "match raw.Persisted.state with";
             line "| None ->";
             line "    report (Missing_field \"state\");";
             line "    Error (List.rev !errors)";
             line "| Some _ when !errors <> [] -> Error (List.rev !errors)";
             (if migrations = [] then
                concat
                  [
                    line "| Some raw_state -> (";
                    indent ~by:4
                      (concat
                         [
                           line "match parse_current_raw raw_state report with"; current_arm ~model;
                         ]);
                  ]
              else restore_arms ~model ~migrations identity);
           ]);
      blank;
    ]

(* --- The whole codec --- *)

(* Spec, the raw record types, [encode] and [restore] *)
let codec ~(model : model) ~(migrations : Migration_chain.hop list) (identity : identity) =
  let has_migrations = migrations <> [] in
  concat
    [
      line "(* The spec this core was generated from. A persisted record carries it. *)";
      Ocaml_restore.spec_module ~name:model.domain ~version:identity.version ~hash:identity.hash;
      blank;
      raw_comment ~model;
      Ocaml_restore.raw_module ~model;
      blank;
      line "(* A restored state, and the migration clauses applied to it *)";
      line "module Restored = struct";
      line "  type t = { state : state; migrated : string list }";
      line "end";
      blank;
      when_ has_migrations (fun () ->
          concat
            [ Ocaml_migrations.migrations ~model ~migrations; raw_state_type ~migrations identity ]);
      persisted_module ~has_migrations;
      encode ~model ~has_migrations identity;
      line
        "let parse_current_raw (raw_state : Raw.t) (report : restore_error -> unit) : state option \
         =";
      indent ~by:2 (Ocaml_restore.parse_raw_body ~model);
      blank;
      restore ~model ~migrations identity;
    ]
