(* PERSIST-01: frozen versions, migration files and their resolution *)

open Test_util
module F = Ears.Finding
module M = Ears.Migration_ast
module P = Ears.Migration_plan
open Migrate_util

let canary = Filename.concat "migrate/canary"
let canary_v1 () = spec_file (canary "versions/canary@1.orthos")
let canary_spec () = spec_file (canary "canary.orthos")

let canary_header = {|migration Canary from "versions/canary@1.orthos" to "canary.orthos"
|}

let canary_plan ?(new_spec = canary_spec ()) items =
  P.resolve ~old_spec:(canary_v1 ()) ~new_spec (migration (canary_header ^ items))

let canary_checked ?new_spec items =
  let plan, static = canary_plan ?new_spec items in
  let { Migrate.findings; evidence; _ } = Migrate.check plan in
  (plan, static @ findings, evidence)

let test_config_change_resolution () =
  (* A literal is the value; any other side a predicate over it *)
  let plan, findings =
    canary_plan "[CFG-01] config floor_ms from 1000 to floor_ms >= 5000 and floor_ms <= 9000.\n"
  in
  expect_kinds "resolves" [] findings;
  (match plan.config_changes with
  | [ c ] ->
      Alcotest.(check string) "id" "CFG-01" c.change_id;
      Alcotest.(check string) "before" "floor_ms == 1000" (Ears.Ast.string_of_expr c.before);
      Alcotest.(check string)
        "after" "floor_ms >= 5000 and floor_ms <= 9000" (Ears.Ast.string_of_expr c.after)
  | _ -> Alcotest.fail "one config change");
  (* The same spec twice is a migration only when it changes configuration *)
  let _, findings = canary_plan "" in
  expect_kinds "same version, no change" [ "migration-version-mismatch" ] findings;
  let edited = { (canary_spec ()) with states = [ "Dark"; "Canary"; "Live"; "Paused" ] } in
  let _, findings = canary_plan ~new_spec:edited "[CFG-01] config floor_ms from 1000 to 5000.\n" in
  expect_kinds "same version, another spec" [ "migration-version-mismatch" ] findings;
  let static items = snd (canary_plan items) in
  expect_kinds "unknown value" [ "unknown-name" ]
    (static "[CFG-01] config floor from 1000 to 5000.\n");
  expect_kinds "reads a field" [ "unknown-name" ]
    (static "[CFG-01] config floor_ms from 1000 to floor_ms >= min_ms.\n");
  expect_kinds "ill-typed" [ "type-mismatch" ]
    (static "[CFG-01] config floor_ms from 1000 to \"x\".\n");
  expect_kinds "changed twice" [ "duplicate-declaration" ]
    (static
       "[CFG-01] config floor_ms from 1000 to 5000.\n[CFG-02] config floor_ms from 5000 to 6000.\n");
  (* Not in the migration grammar's other places *)
  match
    Ears.Parse.migration_of_string (canary_header ^ "[CFG-01] config floor_ms 1000 to 5000.\n")
  with
  | Ok _ -> Alcotest.fail "a config change without from parsed"
  | Error _ -> ()

let test_config_raised () =
  let _, findings, evidence = canary_checked "[CFG-01] config floor_ms from 1000 to 5000.\n" in
  expect_kinds "raised floor" [ "migration-invariant-violation" ] findings;
  let f = List.hd findings in
  Alcotest.(check (list string)) "ids" [ "MIG-=Canary"; "CAN-02" ] f.rule_ids;
  List.iter
    (fun sub -> Alcotest.(check bool) sub true (contains sub (F.format_finding f)))
    [
      "breaks CAN-02 under the new floor_ms (CFG-01: floor_ms == 5000)";
      "the old spec reaches the entity";
      "new floor_ms = 5000";
      "config: floor_ms = 1000";
      "Start(min = ";
      ") [CAN-03]";
    ];
  (* Any canary minimum the old floor admits and the new one does not is a
     witness; which one Z3 picks depends on earlier queries in the process *)
  let text = F.format_finding f in
  let min =
    Scanf.sscanf
      (String.sub text (Test_util.index_of "Start(min = " text) 40)
      "Start(min = %d)" Fun.id
  in
  Alcotest.(check bool)
    (Printf.sprintf "min %d in [1000, 5000)" min)
    true
    (min >= 1000 && min < 5000);
  Alcotest.(check string)
    "violated" "violated"
    (level_of evidence ~clause:"MIG-=Canary" ~rule:"CAN-02");
  (* A predicate on either side: some old floor below some new one *)
  let _, findings, _ =
    canary_checked "[CFG-01] config floor_ms from floor_ms <= 2000 to floor_ms >= 3000.\n"
  in
  expect_kinds "ranges" [ "migration-invariant-violation" ] findings

let test_config_safe () =
  (* Lowering the floor keeps every stored canary above it *)
  let _, findings, evidence =
    canary_checked "[CFG-01] config floor_ms from floor_ms >= 1000 to floor_ms <= 1000.\n"
  in
  expect_kinds "lowered floor" [] findings;
  Alcotest.(check string)
    "proved" "proved (inductive)"
    (level_of evidence ~clause:"MIG-=Canary" ~rule:"CAN-02");
  (* Raising it and every canary below it, with clauses that read the new
     value *)
  let _, findings, _ =
    canary_checked
      {|[CFG-01] config floor_ms from 1000 to 5000.
[MIG-01] Canary where min_ms < floor_ms -> Canary and set min_ms = floor_ms.
[MIG-02] Canary where min_ms >= floor_ms -> Canary.
|}
  in
  expect_kinds "raised and handled" [] findings;
  (* Unchanged, the value is shared: the old floor is the new one *)
  let new_spec = { (canary_spec ()) with version = 2 } in
  let _, findings, _ = canary_checked ~new_spec "" in
  expect_kinds "unchanged" [] findings

let test_config_cli () =
  let code, _, err = run [ "migrate"; "check"; canary "raise.migrate" ] in
  Alcotest.(check int) "raise fails" 1 code;
  List.iter
    (fun sub -> Alcotest.(check bool) sub true (contains sub err))
    [
      "error[migration-invariant-violation] MIG-=Canary, CAN-02";
      "Configuration changes:";
      "CFG-01               floor_ms == 1000 -> floor_ms == 5000";
    ];
  let code, _, err = run [ "migrate"; "check"; canary "handled.migrate" ] in
  Alcotest.(check int) ("handled passes: " ^ err) 0 code;
  let code, _, err = run [ "migrate"; "check"; canary "lower.migrate" ] in
  Alcotest.(check int) ("lower passes: " ^ err) 0 code;
  let code, out, _ = run [ "migrate"; "check"; canary "raise.migrate"; "--format"; "json" ] in
  Alcotest.(check int) "json exit" 1 code;
  let open Yojson.Safe.Util in
  match Yojson.Safe.from_string out |> member "migration" |> member "config_changes" |> to_list with
  | [ c ] ->
      Alcotest.(check (list string))
        "change"
        [ "CFG-01"; "floor_ms"; "floor_ms == 1000"; "floor_ms == 5000" ]
        (List.map (fun k -> c |> member k |> to_string) [ "id"; "config"; "from"; "to" ])
  | _ -> Alcotest.fail "one config change in the JSON"

let test_config_traces () =
  let state ?(emitted = "") ~version ~index ~status ~min ~floor () =
    Printf.sprintf
      {|{ "#meta": { "index": %d, "version": %d }, "status": "%s", "min_ms": %d, "config": { "floor_ms": %d }, "lastEmitted": [%s] }|}
      index version status min floor emitted
  in
  let trace states = Printf.sprintf {|{ "states": [ %s ] }|} (String.concat ", " states) in
  let items =
    {|[CFG-01] config floor_ms from 1000 to 5000.
[MIG-01] Canary where min_ms < floor_ms -> Canary and set min_ms = floor_ms.
[MIG-02] Canary where min_ms >= floor_ms -> Canary.
|}
  in
  let v1 = [ state ~version:1 ~index:0 ~status:"Dark" ~min:0 ~floor:1000 () ] in
  let started =
    state ~emitted:{|"Persist"|} ~version:1 ~index:1 ~status:"Canary" ~min:1000 ~floor:1000 ()
  in
  (* Only configuration changes: one version, no step to mark *)
  let plan, _ = canary_plan items in
  (match Traces.Trace.verify_migration_trace plan (trace (v1 @ [ started ])) with
  | Error [ Traces.Trace.ParseError msg ] ->
      Alcotest.(check bool) msg true (contains "only changes configuration" msg)
  | Ok _ | Error _ -> Alcotest.fail "a same-version migration trace is refused");
  (* With a version bump: the guard reads the new floor *)
  let plan, _ = canary_plan ~new_spec:{ (canary_spec ()) with version = 2 } items in
  let migrated ~min ~floor = state ~version:2 ~index:2 ~status:"Canary" ~min ~floor () in
  (match
     Traces.Trace.verify_migration_trace plan
       (trace (v1 @ [ started; migrated ~min:5000 ~floor:5000 ]))
   with
  | Ok _ -> ()
  | Error vs ->
      Alcotest.failf "valid: %s" (String.concat "; " (List.map Traces.Trace.string_of_violation vs)));
  (match
     Traces.Trace.verify_migration_trace plan
       (trace (v1 @ [ started; migrated ~min:1000 ~floor:5000 ]))
   with
  | Error (_ :: _) -> ()
  | Ok _ | Error [] -> Alcotest.fail "MIG-01 sets the new floor");
  match
    Traces.Trace.verify_migration_trace plan
      (trace (v1 @ [ started; migrated ~min:6000 ~floor:6000 ]))
  with
  | Error (_ :: _) -> ()
  | Ok _ | Error [] -> Alcotest.fail "the new floor is 5000"

let test_snapshot () =
  let source =
    In_channel.with_open_bin (fixture "versions/shipment@1.orthos") In_channel.input_all
  in
  let spec = v1 () in
  let hash = Ears.Spec_hash.hash spec in
  Alcotest.(check (option string))
    "recorded" (Some hash)
    (Ears.Version_snapshot.recorded_hash source);
  expect_kinds "intact" [] (Ears.Version_snapshot.verify ~source ~hash);
  expect_kinds "edited" [ "migration-version-mismatch" ]
    (Ears.Version_snapshot.verify ~source ~hash:"sha256:0");
  expect_kinds "not a snapshot" [ "migration-version-mismatch" ]
    (Ears.Version_snapshot.verify ~source:"domain D {}" ~hash);
  Alcotest.(check string)
    "path" "a/versions/shipment@1.orthos"
    (Ears.Version_snapshot.path ~spec_file:"a/shipment.orthos" spec);
  let parent =
    match
      Ears.Parse.spec_of_string
        {|import "./kid.orthos" as Kid
domain P { entity P { } states { A } initial A events { } commands { } }
|}
    with
    | Ok s -> s
    | Error _ -> Alcotest.fail "parent"
  in
  let frozen =
    Ears.Version_snapshot.render ~source:{|import "./kid.orthos" as Kid|} parent ~hash:"sha256:1"
      ~frozen_uses:[]
  in
  Alcotest.(check bool)
    "imports point out of versions/" true
    (contains {|import "../kid.orthos" as Kid|} frozen)

let test_freeze_cli () =
  let dir = Filename.temp_dir "orthos_freeze" "" in
  let spec = Filename.concat dir "shipment.orthos" in
  let source =
    In_channel.with_open_bin "../examples/order_saga/shipment.orthos" In_channel.input_all
  in
  Out_channel.with_open_bin spec (fun oc -> output_string oc source);
  let code, _, err = run [ "version"; "freeze"; spec ] in
  Alcotest.(check int) ("frozen: " ^ err) 0 code;
  let snapshot = Filename.concat dir "versions/shipment@1.orthos" in
  Alcotest.(check bool) "written" true (Sys.file_exists snapshot);
  Alcotest.(check bool)
    "verbatim" true
    (contains source (In_channel.with_open_bin snapshot In_channel.input_all));
  let code, _, err = run [ "version"; "freeze"; spec ] in
  Alcotest.(check int) "again" 0 code;
  Alcotest.(check bool) "already frozen" true (contains "already frozen" err);
  (* A change without a version bump is refused *)
  Out_channel.with_open_bin spec (fun oc ->
      output_string oc (source ^ "\n[SHP-99] Every Shipment shall have carrier != \"x\".\n"));
  let code, _, err = run [ "version"; "freeze"; spec ] in
  Alcotest.(check int) "refused" 1 code;
  Alcotest.(check bool) "says bump" true (contains "bump" err)

(* A definitions file is frozen with the snapshot: a later change to the
   shared file leaves the frozen version, and its hash, as it was *)
let test_freeze_definitions () =
  let dir = Filename.temp_dir "orthos_freeze_defs" "" in
  let copy name =
    let source = In_channel.with_open_bin ("compile/paths/" ^ name) In_channel.input_all in
    Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc source);
    source
  in
  let policy = copy "rollout_policy.orthos" in
  ignore (copy "window.orthos");
  let spec = Filename.concat dir "window.orthos" in
  let code, _, err = run [ "version"; "freeze"; spec ] in
  Alcotest.(check int) ("frozen: " ^ err) 0 code;
  let versions = Filename.concat dir "versions" in
  let frozen_policy =
    Sys.readdir versions |> Array.to_list
    |> List.filter (fun f -> String.starts_with ~prefix:"rollout_policy@" f)
  in
  Alcotest.(check int) "one frozen copy of the definitions" 1 (List.length frozen_policy);
  let snapshot =
    Sys.readdir versions |> Array.to_list
    |> List.find (fun f -> String.starts_with ~prefix:"window@" f)
    |> Filename.concat versions
  in
  let text = In_channel.with_open_bin snapshot In_channel.input_all in
  Alcotest.(check bool)
    "imports the frozen copy" true
    (contains (Printf.sprintf {|import "./%s" as policy|} (List.hd frozen_policy)) text);
  let frozen_copy = Filename.concat versions (List.hd frozen_policy) in
  Alcotest.(check string)
    "the copy is verbatim" policy
    (In_channel.with_open_bin frozen_copy In_channel.input_all);
  (* Change the shared file's meaning: the frozen version keeps the old
     definitions, and the changed spec is a new version *)
  let changed = Str.global_replace (Str.regexp_string "600000") "600001" policy in
  Alcotest.(check bool) "the fixture has the constant" true (changed <> policy);
  Out_channel.with_open_bin (Filename.concat dir "rollout_policy.orthos") (fun oc ->
      output_string oc changed);
  Alcotest.(check string)
    "the copy is untouched" policy
    (In_channel.with_open_bin frozen_copy In_channel.input_all);
  let code, _, err = run [ "lint"; snapshot ] in
  Alcotest.(check bool) ("the snapshot still loads: " ^ err) true (code = 0 || code = 1);
  Alcotest.(check bool) "no load error" false (contains "cannot" err);
  let code, _, err = run [ "version"; "freeze"; spec ] in
  Alcotest.(check int) ("a changed meaning needs a version bump: " ^ err) 1 code;
  Alcotest.(check bool) "says bump" true (contains "bump" err)

let () =
  Alcotest.run "migrate_config"
    [
      ( "config",
        [
          Alcotest.test_case "config change resolution" `Quick test_config_change_resolution;
          Alcotest.test_case "raised configuration" `Quick test_config_raised;
          Alcotest.test_case "safe configuration changes" `Quick test_config_safe;
          Alcotest.test_case "orthos migrate check with a config change" `Quick test_config_cli;
          Alcotest.test_case "config changes in migration traces" `Quick test_config_traces;
        ] );
      ( "freeze",
        [
          Alcotest.test_case "snapshots" `Quick test_snapshot;
          Alcotest.test_case "orthos version freeze" `Quick test_freeze_cli;
          Alcotest.test_case "freeze copies definitions files" `Quick test_freeze_definitions;
        ] );
    ]
