(* Shared definitions files (F-19), constants and configuration values
   (F-23), end to end through the orthos command *)

open Test_util

(* A fresh directory with these files *)
let dir_with files =
  let dir = Filename.temp_dir "orthos_defs" "" in
  List.iter
    (fun (name, text) ->
      Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc text))
    files;
  dir

let write dir name text =
  Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc text)

let check_exit what expected (code, out, err) =
  if code <> expected then
    Alcotest.failf "%s: exit %d, expected %d\n--- stdout ---\n%s\n--- stderr ---\n%s" what code
      expected out err

let output (_, out, err) = out ^ err

(* --- Shared definitions --- *)

let compat =
  {|// The compatibility rule the registry and the host share
definitions {
  const MIN_MAJOR: Int = 1
  define in_window(v: Int, lo: Int, hi: Int) = lo <= v and v <= hi
  define fits(c: Int, lo: Int, hi: Int) = c >= MIN_MAJOR and in_window(c, lo, hi)
}
|}

let canary =
  {|import "./compat.orthos" as compat

domain Canary {
  const MAX_MS: Int = 1800000
  config floor_ms: Int where floor_ms >= 0
  entity Build { contract: Int, host_lo: Int, host_hi: Int }
  states { Dark, Canary { min_ms: Int } }
  initial Dark where host_lo <= host_hi
  events { Start(c: Int, min: Int), Stop }
  commands { }
}

[CAN-01] While in Canary, Build shall have min_ms >= floor_ms and min_ms >= 0.
[CAN-02] While in Canary, Build shall have compat::fits(contract, host_lo, host_hi)
         and compat::MIN_MAJOR <= contract.
[CAN-03] When Start(c, min) occurs,
         if status == Dark and compat::fits(c, host_lo, host_hi) and min >= floor_ms and min <= MAX_MS,
         the system shall transition to Canary and set contract = c, min_ms = min.
[CAN-04] When Start(c, min) occurs,
         if status == Dark and not (compat::fits(c, host_lo, host_hi) and min >= floor_ms and min <= MAX_MS),
         the system shall reject with "bad canary".
[CAN-05] When Stop occurs, if status == Canary, the system shall transition to Dark.
[CAN-06] When Start(c, min) occurs, if status == Canary, the system shall ignore because "running".
[CAN-07] When Stop occurs, if status == Dark, the system shall ignore because "not running".
|}

let test_definitions_file_lints () =
  let dir = dir_with [ ("compat.orthos", compat) ] in
  let result = run [ "lint"; Filename.concat dir "compat.orthos" ] in
  check_exit "lint compat" 0 result;
  Alcotest.(check bool)
    "says what it checked" true
    (contains "definitions file" (output result) && contains "2 predicates" (output result))

let test_spec_uses_shared_definitions () =
  let dir = dir_with [ ("compat.orthos", compat); ("canary.orthos", canary) ] in
  let result = run [ "lint"; "--format"; "json"; Filename.concat dir "canary.orthos" ] in
  check_exit "lint canary" 0 result;
  let json = Yojson.Safe.from_string (output result) in
  let evidence = Yojson.Safe.Util.(json |> member "evidence" |> to_list) in
  let level id =
    List.find_map
      (fun e ->
        let open Yojson.Safe.Util in
        if member "rule" e = `String id then Some (member "level" e |> to_string) else None)
      evidence
  in
  Alcotest.(check (option string)) "the shared predicate is proved" (Some "proved") (level "CAN-02");
  Alcotest.(check (option string)) "the config bound is proved" (Some "proved") (level "CAN-01")

let test_definitions_rejections () =
  let lint_one name text =
    let dir = dir_with [ (name, text) ] in
    run [ "lint"; Filename.concat dir name ]
  in
  let cases =
    [
      ( "reads a name it does not declare",
        "definitions {\n  define a(x: Int) = x > limit\n}\n",
        "unknown name limit" );
      ( "recursive",
        "definitions {\n  define a(x: Int) = a(x)\n}\n",
        "defined before it, so none is recursive" );
      ( "calls a later predicate",
        "definitions {\n  define a(x: Int) = b(x)\n  define b(x: Int) = x > 0\n}\n",
        "defined before it" );
      ( "imports",
        "import \"./x.orthos\" as x\ndefinitions {\n  const A: Int = 1\n}\n",
        "a definitions file imports nothing" );
      ( "ill-typed constant",
        "definitions {\n  const A: Int = true\n}\n",
        "constant A is Int, but `true` is Bool" );
      ( "constant reads a later constant",
        "definitions {\n  const B: Int = C\n  const C: Int = 1\n}\n",
        "the value of constant B reads C" );
    ]
  in
  List.iter
    (fun (what, text, expected) ->
      let result = lint_one "defs.orthos" text in
      check_exit what 1 result;
      if not (contains expected (output result)) then
        Alcotest.failf "%s: expected %S in\n%s" what expected (output result))
    cases

let test_definitions_misuse () =
  let dir = dir_with [ ("compat.orthos", compat) ] in
  (* a definitions file is not a spec to generate from *)
  let result = run [ "gen"; Filename.concat dir "compat.orthos"; "--target"; "ts" ] in
  check_exit "gen on definitions" 1 result;
  Alcotest.(check bool)
    "says what it is" true
    (contains "this is a definitions file" (output result));
  (* a name the file does not declare *)
  let bad = Str.global_replace (Str.regexp_string "compat::fits(c,") "compat::fit(c," canary in
  write dir "bad.orthos" bad;
  let result = run [ "lint"; Filename.concat dir "bad.orthos" ] in
  check_exit "unknown qualified name" 1 result;
  Alcotest.(check bool) "names it" true (contains "compat::fit" (output result));
  (* a definitions file with errors stops the spec that imports it *)
  write dir "broken.orthos" "definitions {\n  define a(x: Int) = x > limit\n}\n";
  write dir "uses-broken.orthos"
    (Str.global_replace (Str.regexp_string "./compat.orthos") "./broken.orthos" canary);
  let result = run [ "lint"; Filename.concat dir "uses-broken.orthos" ] in
  check_exit "broken definitions" 1 result;
  Alcotest.(check bool)
    "reported in the definitions file" true
    (contains "broken.orthos:2" (output result));
  (* the parser keeps specs and definitions files apart *)
  Alcotest.(check bool)
    "spec_of_string refuses a definitions file" true
    (Result.is_error (Ears.Parse.spec_of_string compat))

(* A change to a shared definition changes the hash of every spec that
   imports it: the generated core is stale, and diff shows the change *)
let test_shared_change_is_visible () =
  let dir = dir_with [ ("compat.orthos", compat); ("canary.orthos", canary) ] in
  let spec = Filename.concat dir "canary.orthos" in
  let core = Filename.concat dir "canary.ts" in
  check_exit "gen" 0 (run [ "gen"; spec; "--target"; "ts"; "-o"; core ]);
  check_exit "fresh" 0 (run [ "gen"; spec; "--target"; "ts"; "-o"; core; "--check" ]);
  let old_dir = dir_with [ ("compat.orthos", compat); ("canary.orthos", canary) ] in
  write dir "compat.orthos"
    (Str.global_replace (Str.regexp_string "MIN_MAJOR: Int = 1") "MIN_MAJOR: Int = 2" compat);
  let result = run [ "gen"; spec; "--target"; "ts"; "-o"; core; "--check" ] in
  check_exit "stale after a shared change" 1 result;
  Alcotest.(check bool) "a hash mismatch" true (contains "spec hash mismatch" (output result));
  let result = run [ "diff"; Filename.concat old_dir "canary.orthos"; spec ] in
  let text = output result in
  Alcotest.(check bool)
    "the changed constant" true
    (contains "const compat::MIN_MAJOR: Int = 1" text
    && contains "const compat::MIN_MAJOR: Int = 2" text);
  Alcotest.(check bool) "the strengthened rule" true (contains "CAN-02 strengthened" text);
  Alcotest.(check bool) "the behaviour change" true (contains "reject (CAN-04)" text)

(* --- Constants and configuration --- *)

let rollout ~where =
  Printf.sprintf
    {|domain Rollout {
  const MAX_MS: Int = 600000
  config floor_ms: Int%s
  entity Rollout { min_ms: Int }
  states { Dark, Canary }
  initial Dark where min_ms == 0
  events { Start(min: Int), Stop }
  commands { }
}

[RO-01] Every Rollout shall have min_ms >= 0.
[RO-02] When Start(min) occurs, if status == Dark and min >= floor_ms and min <= MAX_MS,
        the system shall transition to Canary and set min_ms = min.
[RO-03] When Stop occurs, if status == Canary, the system shall transition to Dark.
|}
    where

(* RO-01 holds only because the configuration's [where] bounds floor_ms:
   without it, a deployment with a negative floor reaches a violation *)
let test_proof_depends_on_config_bound () =
  let proved = run [ "lint"; temp_spec (rollout ~where:" where floor_ms >= 0") ] in
  check_exit "with the bound" 0 proved;
  Alcotest.(check bool) "proved" true (contains "proved" (output proved));
  let violated = run [ "lint"; temp_spec (rollout ~where:"") ] in
  check_exit "without the bound" 1 violated;
  let text = output violated in
  Alcotest.(check bool) "RO-01 is violated" true (contains "RO-01" text);
  Alcotest.(check bool)
    "the witness names the configuration" true
    (contains "config: floor_ms = -" text)

let test_constant_and_config_rejections () =
  let cases =
    [
      ("config of a collection type", "  config limits: Set<Int>\n", "limits");
      ("where reads a field", "  config lo: Int where lo <= min_ms\n", "min_ms");
      ("duplicate constant", "  const MAX_MS: Int = 1\n", "MAX_MS");
      ("constant clashes with a field", "  const min_ms: Int = 1\n", "min_ms");
      ("constant reads a field", "  const X: Int = min_ms + 1\n", "min_ms");
    ]
  in
  List.iter
    (fun (what, decl, name) ->
      let text =
        Str.replace_first
          (Str.regexp_string "  entity Rollout")
          (decl ^ "  entity Rollout")
          (rollout ~where:" where floor_ms >= 0")
      in
      let result = run [ "lint"; temp_spec text ] in
      check_exit what 1 result;
      if not (contains name (output result) && contains "error" (output result)) then
        Alcotest.failf "%s: expected an error naming %s in\n%s" what name (output result))
    cases;
  (* an unused constant or configuration value is a warning *)
  let text =
    Str.replace_first
      (Str.regexp_string "  entity Rollout")
      "  const UNUSED: Int = 1\n  entity Rollout"
      (rollout ~where:" where floor_ms >= 0")
  in
  let result = run [ "lint"; temp_spec text ] in
  check_exit "unused" 0 result;
  Alcotest.(check bool) "warned" true (contains "UNUSED" (output result))

(* The generated cores take the configuration from [configure], and never
   persist it *)
let test_generated_config_api () =
  let spec = temp_spec (rollout ~where:" where floor_ms >= 0") in
  let gen target =
    let out = Filename.temp_file "orthos_cfg" "" in
    check_exit ("gen " ^ target) 0 (run [ "gen"; spec; "--target"; target; "-o"; out ]);
    In_channel.with_open_bin out In_channel.input_all
  in
  let ts = gen "ts" in
  List.iter
    (fun sub -> Alcotest.(check bool) ("ts: " ^ sub) true (contains sub ts))
    [
      "export function configure(values: RolloutConfigValues): ConfigureResult";
      "export function create(init: RolloutInit, config: RolloutConfig)";
      "export function restore(raw: unknown, config: RolloutConfig)";
      "  config: RolloutConfig\n): RolloutStepResult";
      "config.floor_ms";
    ];
  Alcotest.(check bool)
    "ts: encode does not persist it" true
    (contains "export function encode(state: RolloutState): Persisted" ts);
  let rs = gen "rust" in
  List.iter
    (fun sub -> Alcotest.(check bool) ("rust: " ^ sub) true (contains sub rs))
    [
      "pub fn configure(values: RolloutConfigValues) -> Result<RolloutConfig, Vec<ConfigError>>";
      "event: RolloutEvent, config: &RolloutConfig) -> RolloutOutcome";
    ];
  let ml = gen "ocaml" in
  Alcotest.(check bool)
    "ocaml: configure" true
    (contains "let configure ~(floor_ms : int) : (config, config_error list) result" ml)

(* A trace records the configuration it ran under: [orthos verify] checks
   it against the [where] *)
let test_trace_config () =
  let spec = temp_spec (rollout ~where:" where floor_ms >= 0") in
  let trace floor =
    let file = Filename.temp_file "orthos_cfg" ".itf.json" in
    Out_channel.with_open_bin file (fun oc ->
        Printf.fprintf oc
          {|{"vars":["current","config"],"states":[
  {"config":{"floor_ms":{"#bigint":"%d"}},"current":{"status":{"tag":"Dark"},"min_ms":{"#bigint":"0"}}},
  {"#meta":{"index":1,"outcome":"transitioned","rule":"RO-02"},"config":{"floor_ms":{"#bigint":"%d"}},"current":{"status":{"tag":"Canary"},"min_ms":{"#bigint":"7"}}}]}|}
          floor floor);
    file
  in
  check_exit "an allowed configuration" 0 (run [ "verify"; spec; "--trace"; trace 7 ]);
  let result = run [ "verify"; spec; "--trace"; trace (-1) ] in
  check_exit "a configuration its where refuses" 1 result;
  Alcotest.(check bool)
    "says which value" true
    (contains "configuration value floor_ms violates its where" (output result))

let () =
  Alcotest.run "definitions"
    [
      ( "shared definitions",
        [
          ("a definitions file lints", `Quick, test_definitions_file_lints);
          ("a spec proves rules over them", `Quick, test_spec_uses_shared_definitions);
          ("rejected definitions files", `Quick, test_definitions_rejections);
          ("misuse", `Quick, test_definitions_misuse);
          ("a shared change is visible", `Quick, test_shared_change_is_visible);
        ] );
      ( "constants and configuration",
        [
          ("a proof depends on the config bound", `Quick, test_proof_depends_on_config_bound);
          ("rejected declarations", `Quick, test_constant_and_config_rejections);
          ("generated config API", `Quick, test_generated_config_api);
          ("traces record it", `Quick, test_trace_config);
        ] );
    ]
