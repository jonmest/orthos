(* PERSIST-01: frozen versions, migration files and their resolution *)

open Test_util
module F = Ears.Finding
module M = Ears.Migration_ast
module P = Ears.Migration_plan

let write_temp name content =
  let dir = Filename.temp_dir "orthos_verify_mig" "" in
  let path = Filename.concat dir name in
  Out_channel.with_open_bin path (fun oc -> output_string oc content);
  path

let test_verify_migration_valid_and_illegal () =
  let valid_trace =
    {|{
  "states": [
    { "#meta": { "index": 0, "version": 1 }, "status": "PendingLabel", "carrier": "", "tracking_number": "", "delivery_attempts": 0, "lastEmitted": [] },
    { "#meta": { "index": 1, "version": 1 }, "status": "LabelCreated", "carrier": "DHL", "tracking_number": "T1", "delivery_attempts": 0, "lastEmitted": ["PrintShippingLabel"] },
    { "#meta": { "index": 2, "version": 1 }, "status": "InTransit", "carrier": "DHL", "tracking_number": "T1", "delivery_attempts": 0, "lastEmitted": ["DispatchCarrier"] },
    { "#meta": { "index": 3, "version": 1 }, "status": "DeliveryFailed", "carrier": "DHL", "tracking_number": "T1", "delivery_attempts": 1, "lastEmitted": ["ScheduleRedelivery"] },
    { "#meta": { "index": 4, "version": 2 }, "status": "AwaitingRedelivery", "carrier": "DHL", "tracking_number": "T1", "delivery_attempts": 1, "return_reason": "", "lastEmitted": [] },
    { "#meta": { "index": 5, "version": 2 }, "status": "InTransit", "carrier": "DHL", "tracking_number": "T1", "delivery_attempts": 1, "return_reason": "", "lastEmitted": ["DispatchCarrier"] }
  ]
}|}
  in
  let trace_path = write_temp "valid.itf.json" valid_trace in
  let code, out, err =
    run
      [
        "verify";
        "--migration";
        "migrate/shipment/split.migrate";
        "--trace";
        trace_path;
        "--format";
        "json";
      ]
  in
  Alcotest.(check int) ("valid migration trace: " ^ out ^ err) 0 code;

  (* Wrong target state on migration step *)
  let bad_target =
    {|{
  "states": [
    { "#meta": { "index": 0, "version": 1 }, "status": "PendingLabel", "carrier": "", "tracking_number": "", "delivery_attempts": 0, "lastEmitted": [] },
    { "#meta": { "index": 1, "version": 1 }, "status": "LabelCreated", "carrier": "DHL", "tracking_number": "T1", "delivery_attempts": 0, "lastEmitted": ["PrintShippingLabel"] },
    { "#meta": { "index": 2, "version": 1 }, "status": "InTransit", "carrier": "DHL", "tracking_number": "T1", "delivery_attempts": 0, "lastEmitted": ["DispatchCarrier"] },
    { "#meta": { "index": 3, "version": 1 }, "status": "DeliveryFailed", "carrier": "DHL", "tracking_number": "T1", "delivery_attempts": 1, "lastEmitted": ["ScheduleRedelivery"] },
    { "#meta": { "index": 4, "version": 2 }, "status": "AwaitingReturn", "carrier": "DHL", "tracking_number": "T1", "delivery_attempts": 1, "return_reason": "wrong", "lastEmitted": [] }
  ]
}|}
  in
  let bad_path = write_temp "bad_target.itf.json" bad_target in
  let code, out, _ =
    run
      [
        "verify";
        "--migration";
        "migrate/shipment/split.migrate";
        "--trace";
        bad_path;
        "--format";
        "json";
      ]
  in
  Alcotest.(check int) "bad target fails" 1 code;
  Alcotest.(check bool) "trace-illegal-migration" true (contains "trace-illegal-migration" out);

  (* Missing #meta.version *)
  let no_ver =
    {|{ "states": [ { "#meta": { "index": 0 }, "status": "PendingLabel", "carrier": "", "tracking_number": "", "delivery_attempts": 0 } ] }|}
  in
  let no_ver_path = write_temp "no_ver.itf.json" no_ver in
  let code, out, _ =
    run
      [
        "verify";
        "--migration";
        "migrate/shipment/split.migrate";
        "--trace";
        no_ver_path;
        "--format";
        "json";
      ]
  in
  Alcotest.(check int) "missing version fails" 1 code;
  Alcotest.(check bool) "invalid-trace" true (contains "invalid-trace" out)

let test_verify_migration_host () =
  let mig = "compile/migrate/risk/risk.migrate" in
  let ok_trace =
    {|{
  "states": [
    { "#meta": { "index": 0, "version": 1 }, "status": "Open", "amount": 50, "lastEmitted": [] },
    { "#meta": { "index": 1, "version": 2 }, "status": "Open", "amount": 50, "score": 42, "lastEmitted": [] },
    { "#meta": { "index": 2, "version": 2 }, "status": "Closed", "amount": 50, "score": 42, "lastEmitted": [] }
  ]
}|}
  in
  let ok_path = write_temp "host_ok.itf.json" ok_trace in
  let code, out, err =
    run [ "verify"; "--migration"; mig; "--trace"; ok_path; "--format"; "json" ]
  in
  Alcotest.(check int) ("valid host trace: " ^ out ^ err) 0 code;

  let bad_host =
    {|{
  "states": [
    { "#meta": { "index": 0, "version": 1 }, "status": "Open", "amount": 50, "lastEmitted": [] },
    { "#meta": { "index": 1, "version": 2 }, "status": "Open", "amount": 50, "score": -5, "lastEmitted": [] }
  ]
}|}
  in
  let bad_path = write_temp "host_bad.itf.json" bad_host in
  let code, out, _ =
    run [ "verify"; "--migration"; mig; "--trace"; bad_path; "--format"; "json" ]
  in
  Alcotest.(check int) "host contract failure" 1 code;
  Alcotest.(check bool)
    "reports trace-illegal-migration" true
    (contains "trace-illegal-migration" out)

let test_diff_workflow () =
  let v1 = "migrate/shipment/versions/shipment@1.orthos" in
  let v2 = "migrate/shipment/shipment.orthos" in
  (* 1. diff without --migration reports migration-unmapped-state *)
  let code, out, err = run [ "diff"; "--format"; "json"; "--allow-weakening"; v1; v2 ] in
  Alcotest.(check int) ("diff json: " ^ err) 0 code;
  Alcotest.(check bool) "unmapped state warning" true (contains "migration-unmapped-state" out);
  Alcotest.(check bool) "names DeliveryFailed" true (contains "DeliveryFailed" out);

  let code, md, err = run [ "diff"; "--format"; "md"; "--allow-weakening"; v1; v2 ] in
  Alcotest.(check int) ("diff md: " ^ err) 0 code;
  Alcotest.(check bool) "In-flight entities section" true (contains "## In-flight entities" md);
  Alcotest.(check bool) "emit-migration hint" true (contains "--emit-migration" md);

  (* 2. diff --emit-migration drafts a .migrate file *)
  let dir = Filename.temp_dir "orthos_emit_mig" "" in
  let draft_path = Filename.concat dir "draft.migrate" in
  let code, _, err = run [ "diff"; "--allow-weakening"; "--emit-migration"; draft_path; v1; v2 ] in
  Alcotest.(check int) ("emit-migration: " ^ err) 0 code;
  let draft = In_channel.with_open_bin draft_path In_channel.input_all in
  Alcotest.(check bool) "has migration header" true (contains "migration Shipment" draft);
  Alcotest.(check bool) "has DeliveryFailed stub" true (contains "DeliveryFailed ->" draft);
  Alcotest.(check bool) "has return_reason set" true (contains "set return_reason =" draft);

  (* 3. diff --migration includes In-flight entities with M1-M7 *)
  let code, md_mig, err =
    run
      [
        "diff";
        "--format";
        "md";
        "--allow-weakening";
        "--migration";
        "migrate/shipment/split.migrate";
        v1;
        v2;
      ]
  in
  Alcotest.(check int) ("diff --migration: " ^ err) 0 code;
  Alcotest.(check bool) "In-flight entities" true (contains "## In-flight entities" md_mig);
  Alcotest.(check bool) "lists MIG-01" true (contains "MIG-01" md_mig);
  Alcotest.(check bool) "lists MIG-02" true (contains "MIG-02" md_mig)

let test_review_migration () =
  let code, md, err =
    run
      [
        "doc";
        "--as";
        "review";
        "--format";
        "md";
        "--migration";
        "migrate/shipment/split.migrate";
        "migrate/shipment/shipment.orthos";
      ]
  in
  Alcotest.(check int) ("review --migration md: " ^ err) 0 code;
  Alcotest.(check bool) "Migration section" true (contains "## Migration" md);
  Alcotest.(check bool) "clauses listed" true (contains "MIG-01" md);
  Alcotest.(check bool) "host assumptions" true (contains "Host assumptions" md);

  let code, js, err =
    run
      [
        "doc";
        "--as";
        "review";
        "--format";
        "json";
        "--migration";
        "compile/migrate/risk/risk.migrate";
        "compile/migrate/risk/risk.orthos";
      ]
  in
  Alcotest.(check int) ("review --migration json: " ^ err) 0 code;
  Alcotest.(check bool) "migration json" true (contains "\"host_assumptions\"" js);
  Alcotest.(check bool) "host field score" true (contains "\"score\"" js)

let test_check_locks_migration () =
  (* Lock SHP-19 on shipment-draft.orthos, then lock --check with naive.migrate which violates SHP-19 *)
  let dir = Filename.temp_dir "orthos_lock_mig" "" in
  let lock_path = Filename.concat dir "shipment-draft.lock.json" in
  let code, _, err =
    run [ "lock"; "--lock"; lock_path; "migrate/shipment/shipment-draft.orthos"; "SHP-19" ]
  in
  Alcotest.(check int) ("lock SHP-19: " ^ err) 0 code;
  let code, out, _ =
    run
      [
        "lock";
        "--check";
        "--format";
        "json";
        "--lock";
        lock_path;
        "--migration";
        "migrate/shipment/naive.migrate";
        "migrate/shipment/shipment-draft.orthos";
      ]
  in
  Alcotest.(check int) "lock --check fails on a locked rule the migration violates" 1 code;
  Alcotest.(check bool)
    "reports migration-invariant-violation" true
    (contains "migration-invariant-violation" out);
  Alcotest.(check bool) "cross-references locked rule" true (contains "[locked rule]" out)

let test_mcp_migrate_check () =
  let reqs =
    String.concat "\n"
      [
        {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2024-11-05","capabilities":{},"clientInfo":{"name":"test","version":"1"}}}|};
        {|{"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}|};
        {|{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"orthos_migrate_check","arguments":{"migration_path":"migrate/shipment/split.migrate"}}}|};
      ]
    ^ "\n"
  in
  let out, into, err =
    Unix.open_process_args_full "../bin/main.exe" [| "../bin/main.exe"; "mcp" |]
      (Unix.environment ())
  in
  output_string into reqs;
  close_out into;
  let stdout = In_channel.input_all out in
  let stderr = In_channel.input_all err in
  ignore (Unix.close_process_full (out, into, err));
  Alcotest.(check bool)
    ("tools/list includes orthos_migrate_check: " ^ stderr)
    true
    (contains "orthos_migrate_check" stdout);
  Alcotest.(check bool)
    ("migrate check succeeded: " ^ stdout)
    true
    (contains "\"ok\":true" stdout && not (contains "\"isError\":true" stdout))

let () =
  Alcotest.run "migrate_workflow"
    [
      ( "verify",
        [
          Alcotest.test_case "valid and illegal migration traces" `Quick
            test_verify_migration_valid_and_illegal;
          Alcotest.test_case "host ensures in migration traces" `Quick test_verify_migration_host;
        ] );
      ( "workflow",
        [
          Alcotest.test_case "diff unmapped-state, emit-migration, and --migration" `Quick
            test_diff_workflow;
          Alcotest.test_case "review --migration" `Quick test_review_migration;
          Alcotest.test_case "lock --check --migration" `Quick test_check_locks_migration;
          Alcotest.test_case "MCP orthos_migrate_check" `Quick test_mcp_migrate_check;
        ] );
    ]
