(* PERSIST-01: spec versions, the spec hash and the generated codecs *)

open Test_util

let parse source =
  match Ears.Parse.spec_of_string source with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"spec" e)

let counter ?(version = "") ?(comment = "") ?(rule = "n >= 0") () =
  Printf.sprintf
    {|%s
domain Counter {
  %s
  entity Counter { n: Int }
  states { Open, Done }
  initial Open where n == 0
  events { Inc }
  commands { }
}

[C-01] Every Counter shall have %s.
[C-02] When Inc occurs, if status == Open, the system shall stay and set n = n + 1.
|}
    comment version rule

(* [s] with every [sub] replaced by [by] *)
let replace_all ~sub ~by s =
  let n = String.length sub in
  let buf = Buffer.create (String.length s) in
  let rec go i =
    if i > String.length s - n then Buffer.add_string buf (String.sub s i (String.length s - i))
    else if String.sub s i n = sub then (
      Buffer.add_string buf by;
      go (i + n))
    else (
      Buffer.add_char buf s.[i];
      go (i + 1))
  in
  go 0;
  Buffer.contents buf

(* --- SHA-256 --- *)

let test_sha256 () =
  let check input expected =
    Alcotest.(check string) (Printf.sprintf "%S" input) expected (Ears.Spec_hash.sha256_hex input)
  in
  check "" "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
  check "abc" "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
  (* two blocks *)
  check "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
    "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1";
  (* the padding fills a block exactly *)
  check (String.make 55 'a') "9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318"

(* --- Versions --- *)

let test_version () =
  Alcotest.(check int) "default" 1 (parse (counter ())).version;
  Alcotest.(check int) "declared" 3 (parse (counter ~version:"version 3" ())).version;
  (match Ears.Parse.spec_of_string (counter ~version:"version 0" ()) with
  | Error e -> Alcotest.(check bool) "says why" true (contains "at least 1" e.message)
  | Ok _ -> Alcotest.fail "version 0 accepted");
  (match Ears.Parse.spec_of_string (counter ~version:"revision 2" ()) with
  | Error e -> Alcotest.(check bool) "names version" true (contains "expected version" e.message)
  | Ok _ -> Alcotest.fail "revision accepted");
  (* [version] stays usable as a name *)
  let spec =
    parse
      {|domain V {
  entity V { version: Int }
  states { A }
  initial A
  events { Put(version: Int) }
  commands { }
}
[V-01] When Put(version) occurs, the system shall stay and set version = version.
|}
  in
  Alcotest.(check int) "a field named version" 1 spec.version

(* --- The hash --- *)

let hash source = Ears.Spec_hash.hash (parse source)

let test_hash_is_stable () =
  let base = hash (counter ()) in
  Alcotest.(check bool) "sha256 prefix" true (String.starts_with ~prefix:"sha256:" base);
  Alcotest.(check int) "64 hex digits" (7 + 64) (String.length base);
  Alcotest.(check string)
    "comments do not count" base
    (hash (counter ~comment:"// a comment\n\n\n// another" ()));
  Alcotest.(check string)
    "layout does not count" base
    (hash (String.concat "  \n" (String.split_on_char '\n' (counter ()))));
  Alcotest.(check string) "the version does not count" base (hash (counter ~version:"version 2" ()))

let test_hash_covers_the_spec () =
  let base = hash (counter ()) in
  let differs what source = Alcotest.(check bool) what true (hash source <> base) in
  differs "a changed invariant" (counter ~rule:"n >= 1" ());
  differs "a renamed state" (replace_all ~sub:"Done" ~by:"Closed" (counter ()));
  differs "a renamed rule" (replace_all ~sub:"C-01" ~by:"C-09" (counter ()));
  (* Delivery, resource and crash-consistency declarations change what the
     spec means *)
  let with_events events = replace_all ~sub:"events { Inc }" ~by:events (counter ()) in
  differs "an at-least-once event" (with_events "events { Inc at-least-once }");
  let with_commands commands = replace_all ~sub:"commands { }" ~by:commands (counter ()) in
  let saving = hash (with_commands "commands { Save }") in
  Alcotest.(check bool)
    "a persisting command" true
    (hash (with_commands "commands { Save persists }") <> saving);
  Alcotest.(check bool)
    "an acquiring command" true
    (hash (with_commands "commands { Save acquires slot }") <> saving)

(* The states of an imported spec are part of the hash: a sub-machine
   value is one of them; the import's path is not *)
let test_hash_covers_imported_states () =
  let parent path =
    parse
      (Printf.sprintf
         {|import "%s" as Kid
domain P {
  entity P { kid: Kid }
  states { A }
  initial A
  events { }
  commands { }
}
|}
         path)
  in
  let h ?(states = [ "Idle"; "Active" ]) path =
    Ears.Spec_hash.hash ~imported_states:[ ("Kid", states) ] (parent path)
  in
  Alcotest.(check string) "the path does not count" (h "kid.orthos") (h "../kid.orthos");
  Alcotest.(check bool) "the states count" true (h "kid.orthos" <> h ~states:[ "Idle" ] "kid.orthos")

(* --- Codegen --- *)

let test_codec_codegen () =
  let model = Model.Ir.of_spec (parse (counter ~version:"version 4" ())) in
  let h = hash (counter ()) in
  let has what sub code =
    if not (contains sub code) then Alcotest.failf "%s: expected %S in:\n%s" what sub code
  in
  let ts = Codegen.Ts.generate model in
  has "TS SPEC"
    (Printf.sprintf {|export const SPEC = { name: "Counter", version: 4, hash: "%s" } as const;|} h)
    ts;
  has "TS encode" "export function encode(state: CounterState): Persisted {" ts;
  has "TS restore" "export function restore(raw: unknown): RestoreResult {" ts;
  has "TS Int as a string" "n: String(state.n)," ts;
  let rs = Codegen.Rust.generate model in
  has "Rust SPEC" "    version: 4,\n" rs;
  has "Rust raw record"
    "pub struct CounterRaw {\n    pub status: Option<String>,\n    pub n: Option<i64>,\n}" rs;
  has "Rust restore" "pub fn restore(raw: Persisted) -> Result<Restored, Vec<RestoreError>> {" rs;
  let ml = Codegen.Ocaml.generate model in
  has "OCaml Spec" "module Spec = struct\n  let name = \"Counter\"\n  let version = 4\n" ml;
  has "OCaml raw record"
    "module Raw = struct\n  type t = {\n    status : string option;\n    n : int option;\n  }" ml;
  has "OCaml restore" "let restore (raw : Persisted.t) : (Restored.t, restore_error list) result ="
    ml

let test_migration_chain_codegen () =
  let v1 = parse (counter ~version:"version 1" ()) in
  let v2 =
    parse
      {|domain Counter {
  version 2
  entity Counter { n: Int, tag_label: String }
  states { Open, Done }
  initial Open where n == 0 and tag_label == ""
  events { Inc }
  commands { }
}
[C-01] Every Counter shall have n >= 0.
[C-02] When Inc occurs, if status == Open, the system shall stay and set n = n + 1.
|}
  in
  let v3 =
    parse
      {|domain Counter {
  version 3
  entity Counter { n: Int, tag_label: String, score: Int }
  states { Open, Done }
  initial Open where n == 0 and tag_label == "" and score >= 0
  events { Inc }
  commands { }
}
[C-01] Every Counter shall have n >= 0.
[C-02] Every Counter shall have score >= 0.
[C-03] When Inc occurs, if status == Open, the system shall stay and set n = n + 1.
|}
  in
  let parse_mig s =
    match Ears.Parse.migration_of_string s with
    | Ok m -> m
    | Error e -> Alcotest.failf "migration parse error: %s" e.message
  in
  let m12 =
    parse_mig
      {|migration Counter
  from "v1.orthos"
  to   "v2.orthos"
[M-01] set tag_label = "init".
|}
  in
  let m23 =
    parse_mig
      {|migration Counter
  from "v2.orthos"
  to   "v3.orthos"
[M-02] set score = host ensures score >= 0.
|}
  in
  let p12, f12 = Ears.Migration_plan.resolve ~old_spec:v1 ~new_spec:v2 m12 in
  let p23, f23 = Ears.Migration_plan.resolve ~old_spec:v2 ~new_spec:v3 m23 in
  Alcotest.(check int) "p12 no errors" 0 (List.length (Ears.Finding.errors f12));
  Alcotest.(check int) "p23 no errors" 0 (List.length (Ears.Finding.errors f23));
  let ir1 = Model.Ir.of_spec v1 and ir2 = Model.Ir.of_spec v2 and ir3 = Model.Ir.of_spec v3 in
  let hop12 = { Codegen.Migration_chain.old_model = ir1; new_model = ir2; plan = p12 } in
  let hop23 = { Codegen.Migration_chain.old_model = ir2; new_model = ir3; plan = p23 } in
  (* Out-of-order hops get sorted and validated *)
  let chain =
    match Codegen.Migration_chain.validate ~current:ir3 [ hop23; hop12 ] with
    | Ok c -> c
    | Error msg -> Alcotest.failf "expected valid chain: %s" msg
  in
  Alcotest.(check int) "2 hops" 2 (List.length chain);
  (* Gap detection *)
  (match Codegen.Migration_chain.validate ~current:ir3 [ hop12 ] with
  | Error msg -> Alcotest.(check bool) "ends at v2" true (contains "ends at version 2" msg)
  | Ok _ -> Alcotest.fail "expected gap error");
  let has what sub code =
    if not (contains sub code) then Alcotest.failf "%s: expected %S" what sub
  in
  (* TS multi-hop with host *)
  let ts = Codegen.Ts.generate ~migrations:chain ir3 in
  has "TS V1" "export namespace V1 {" ts;
  has "TS V2" "export namespace V2 {" ts;
  has "TS MigrationHost" "export type MigrationHost = {" ts;
  has "TS migrateFromV1"
    "export function migrateFromV1(old: V1.State, host: MigrationHost): RestoreResult" ts;
  has "TS migrateFromV2"
    "export function migrateFromV2(old: V2.State, host: MigrationHost): RestoreResult" ts;
  (* TS single-hop without host has NO MigrationHost *)
  let ts_no_host = Codegen.Ts.generate ~migrations:[ hop12 ] ir2 in
  Alcotest.(check bool) "no MigrationHost when unused" false (contains "MigrationHost" ts_no_host);
  (* Rust multi-hop *)
  let rs = Codegen.Rust.generate ~migrations:chain ir3 in
  has "Rust v1" "pub mod v1 {" rs;
  has "Rust v2" "pub mod v2 {" rs;
  has "Rust MigrationHost" "pub trait MigrationHost {" rs;
  has "Rust migrate_from_v1" "pub fn migrate_from_v1(old: &v1::State, host: &impl MigrationHost)" rs;
  (* OCaml multi-hop *)
  let ml = Codegen.Ocaml.generate ~migrations:chain ir3 in
  has "OCaml V1" "module V1 = struct" ml;
  has "OCaml V2" "module V2 = struct" ml;
  has "OCaml Migration_host" "module Migration_host = struct" ml;
  has "OCaml migrate_from_v1" "let migrate_from_v1 (old : V1.state) (host : Migration_host.t)" ml

let () =
  Alcotest.run "persist"
    [
      ( "hash",
        [
          Alcotest.test_case "sha256" `Quick test_sha256;
          Alcotest.test_case "insensitive to comments, layout and version" `Quick
            test_hash_is_stable;
          Alcotest.test_case "covers the spec" `Quick test_hash_covers_the_spec;
          Alcotest.test_case "covers imported states" `Quick test_hash_covers_imported_states;
        ] );
      ("version", [ Alcotest.test_case "version N" `Quick test_version ]);
      ( "codegen",
        [
          Alcotest.test_case "SPEC, encode and restore" `Quick test_codec_codegen;
          Alcotest.test_case "migration chain, host and frozen types" `Quick
            test_migration_chain_codegen;
        ] );
    ]
