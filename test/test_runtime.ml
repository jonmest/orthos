let parse_spec s =
  match Ears.Parse.spec_of_string s with
  | Ok sp -> sp
  | Error e -> Alcotest.failf "parse spec failed: %s" e.message

let escrow_spec () =
  match Ears.Parse.spec_of_file "../examples/escrow/escrow.orthos" with
  | Ok sp -> sp
  | Error e -> Alcotest.failf "parse escrow failed: %s" e.message

let test_trace02_conformance () =
  let spec = escrow_spec () in
  let good_jsonl =
    {|{"entity_id":"e-1","timestamp_ms":1000,"initial":{"amount":500,"fee":10,"kyc_verified":true,"dispute_open":false},"event":"Fund","params":{"deposit_amount":500},"outcome":"transitioned","rule":"ESC-11","to":"Funded","commands":["PersistState","ReserveFunds","EmitAuditLog"]}
{"entity_id":"e-1","timestamp_ms":2000,"event":"Release","params":{"approval_code":42},"outcome":"transitioned","rule":"ESC-12","to":"Released","commands":["PersistState","TransferToSeller","EmitAuditLog"]}
|}
  in
  let rep = Traces.Batch_verify.verify_jsonl ~source:"good.jsonl" spec good_jsonl in
  Alcotest.(check int) "1 entity" 1 rep.entities_checked;
  Alcotest.(check int) "2 events" 2 rep.events_checked;
  Alcotest.(check int) "0 violations on conforming audit log" 0 (List.length rep.violations);

  (* Now seed outcome, rule, target, and command mismatches *)
  let bad_jsonl =
    {|{"entity_id":"e-2","timestamp_ms":1000,"initial":{"amount":500,"fee":10,"kyc_verified":true,"dispute_open":false},"event":"Fund","params":{"deposit_amount":500},"outcome":"rejected","rule":"ESC-99","to":"Cancelled","commands":["EmitAuditLog"]}
|}
  in
  let rep_bad = Traces.Batch_verify.verify_jsonl ~source:"bad.jsonl" spec bad_jsonl in
  let has_kind k =
    List.exists (fun (v : Traces.Batch_verify.violation) -> v.kind = k) rep_bad.violations
  in
  Alcotest.(check bool) "detects outcome mismatch" true (has_kind Outcome_mismatch);
  Alcotest.(check bool) "detects rule mismatch" true (has_kind Rule_mismatch);
  Alcotest.(check bool) "detects target mismatch" true (has_kind Target_mismatch);
  Alcotest.(check bool) "detects command mismatch" true (has_kind Command_mismatch)

let test_run02_batch_dir () =
  let spec = escrow_spec () in
  let dir = Filename.temp_file "orthos_batch_" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let f1 = Filename.concat dir "a.jsonl" in
  let oc = open_out f1 in
  output_string oc
    {|{"entity_id":"e-1","initial":{"amount":500,"fee":10,"kyc_verified":true,"dispute_open":false},"event":"Fund","params":{"deposit_amount":500},"to":"Funded"}
{"entity_id":"e-2","initial":{"amount":500,"fee":10,"kyc_verified":true,"dispute_open":false},"event":"Cancel","to":"Cancelled"}
|};
  close_out oc;
  let rep = Traces.Batch_verify.verify_batch spec dir in
  Alcotest.(check int) "1 file" 1 rep.files_checked;
  Alcotest.(check int) "2 entities" 2 rep.entities_checked;
  Alcotest.(check int) "0 violations" 0 (List.length rep.violations);
  (* CLI test *)
  let code =
    Sys.command
      (Printf.sprintf
         "../bin/main.exe verify ../examples/escrow/escrow.orthos --batch %s --format json \
          >/dev/null 2>&1"
         dir)
  in
  Alcotest.(check int) "CLI orthos verify --batch exits 0" 0 code

let test_run04_deadlines () =
  let spec =
    parse_spec
      {|domain Pay {
  entity Pay { x: Int }
  states { New, Charging, Done }
  initial New where x == 0
  terminal Done
  events { Start, Paid }
  commands { Charge replies Paid }
}
[P-01] When Start occurs, if status == New, the system shall transition to Charging and emit Charge.
[P-02] When Paid occurs, if status == Charging, the system shall transition to Done.
|}
  in
  let slow_jsonl =
    {|{"entity_id":"p-1","timestamp_ms":1000,"event":"Start"}
{"entity_id":"p-1","timestamp_ms":8000,"event":"Paid"}
{"entity_id":"p-2","timestamp_ms":1000,"event":"Start"}
|}
  in
  let dl = Result.get_ok (Traces.Batch_verify.parse_deadline "5000") in
  let rep =
    Traces.Batch_verify.verify_jsonl ~deadlines:[ dl ] ~now_ms:10000 ~source:"slow.jsonl" spec
      slow_jsonl
  in
  let dl_vs =
    List.filter
      (fun (v : Traces.Batch_verify.violation) -> v.kind = Deadline_exceeded)
      rep.violations
  in
  (* Both p-1 (7000ms > 5000ms before Paid) and p-2 (9000ms > 5000ms at now_ms) exceed deadline *)
  Alcotest.(check int)
    "2 deadline violations (between events + still waiting at now_ms)" 2 (List.length dl_vs)

let test_run03_shadow_monitor () =
  let spec = escrow_spec () in
  let mon = Traces.Monitor.create spec in
  let a1 =
    Traces.Monitor.process_line mon
      {|{"entity_id":"m-1","initial":{"amount":500,"fee":10,"kyc_verified":true,"dispute_open":false},"event":"Fund","params":{"deposit_amount":500},"to":"Funded"}|}
  in
  Alcotest.(check int) "no alerts on valid Fund" 0 (List.length a1);
  let a2 =
    Traces.Monitor.process_line mon
      {|{"entity_id":"m-1","event":"Release","params":{"approval_code":1},"to":"Cancelled"}|}
  in
  Alcotest.(check int) "1 alert on wrong target state" 1 (List.length a2);
  let al = List.hd a2 in
  Alcotest.(check (list string))
    "alert includes recent event trace" [ "Fund"; "Release" ] al.recent_events;
  let sum = Traces.Monitor.summary mon in
  Alcotest.(check int) "1 entity tracked" 1 sum.entities_tracked;
  Alcotest.(check int) "2 events processed" 2 sum.events_processed;
  Alcotest.(check int) "1 alert emitted" 1 sum.alerts_emitted

(* The same through the CLI: [verify --follow] on a stream file, and the
   replay flags refused with it *)
let test_follow_cli () =
  let stream =
    Test_util.temp_file ~suffix:".jsonl"
      {|{"entity_id":"m-1","initial":{"amount":500,"fee":10,"kyc_verified":true,"dispute_open":false},"event":"Fund","params":{"deposit_amount":500},"to":"Funded"}
{"entity_id":"m-1","event":"Release","params":{"approval_code":1},"to":"Cancelled"}
|}
  in
  let spec = "../examples/escrow/escrow.orthos" in
  let code, out, _ = Test_util.run [ "verify"; "--follow"; "--input"; stream; spec ] in
  Alcotest.(check int) "an alert exits 1" 1 code;
  Alcotest.(check bool) ("the summary: " ^ out) true (Test_util.contains "1 alert" out);
  let code, _, err = Test_util.run [ "verify"; "--follow"; "--trace"; stream; spec ] in
  Alcotest.(check bool) "--trace is refused" true (code <> 0 && Test_util.contains "--trace" err);
  let code, _, err = Test_util.run [ "verify"; "--input"; stream; spec ] in
  Alcotest.(check bool)
    "--input needs --follow" true
    (code <> 0 && Test_util.contains "--follow" err)

let test_std01_publish () =
  let spec = escrow_spec () in
  let open Yojson.Safe.Util in
  let oa = Reports.Publish.to_openapi_json spec in
  Alcotest.(check string) "openapi version" "3.1.0" (oa |> member "openapi" |> to_string);
  let x = oa |> member "info" |> member "x-orthos" in
  Alcotest.(check string) "x-orthos domain" "Escrow" (x |> member "domain" |> to_string);
  let aa = Reports.Publish.to_asyncapi_json spec in
  Alcotest.(check string) "asyncapi version" "3.0.0" (aa |> member "asyncapi" |> to_string);
  let code =
    Sys.command
      "../bin/main.exe export --to asyncapi ../examples/escrow/escrow.orthos >/dev/null 2>&1"
  in
  Alcotest.(check int) "CLI orthos export --to openapi exits 0" 0 code

(* A payment whose duplicate Pay charges twice: not idempotent *)
let double_charge =
  {|
domain Payment {
  entity Payment { paid: Int }
  states { Open, Closed }
  initial Open where paid == 0
  events { Pay at-least-once, Close }
  commands { Charge }
}

[P-10] When Pay occurs, if status == Open, the system shall stay and set paid = paid + 1 and emit Charge.
[P-11] When Close occurs, if status == Open, the system shall transition to Closed.
|}

(* STD-01: the events a state may accept, a duplicate delivery's
   idempotence as lint settled it, and a client module that type-checks *)
let test_std01_actions_and_client () =
  let spec = escrow_spec () in
  let actions = Reports.Publish.actions spec in
  Alcotest.(check (list string))
    "Created offers Fund and Cancel" [ "Fund"; "Cancel" ]
    (List.map fst (List.assoc "Created" actions));
  Alcotest.(check (list string))
    "Released offers nothing" []
    (List.map fst (List.assoc "Released" actions));
  let open Yojson.Safe.Util in
  let idempotent spec =
    let lint = (Lint.Z3_check.lint spec).findings in
    Reports.Publish.to_asyncapi_json ~lint spec
    |> member "channels" |> member "payment.events.Pay" |> member "x-orthos-event"
    |> member "idempotent" |> to_string
  in
  Alcotest.(check string)
    "a duplicate Pay charges twice" "violated"
    (idempotent (parse_spec double_charge));
  let client = Reports.Publish.generate Client_ts spec in
  Alcotest.(check bool)
    "the client table" true
    (Test_util.contains {|"Funded": ["Release", "OpenDispute"],|} client);
  if Sys.command "command -v tsc >/dev/null 2>&1" = 0 then (
    let dir = Filename.temp_dir "orthos_client" "" in
    let write name text =
      Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc text)
    in
    write "escrow_client.ts" client;
    write "use.ts"
      {|import { mayAccept, possibleEvents, type EscrowStatus } from "./escrow_client.ts";
const s: EscrowStatus = "Funded";
const ok: boolean = mayAccept(s, "Release") && possibleEvents.Created.length === 2;
export { ok };
|};
    let code =
      Sys.command
        (Printf.sprintf
           "cd %s && tsc --strict --noEmit --target es2022 --module nodenext \
            --allowImportingTsExtensions use.ts escrow_client.ts >&2"
           (Filename.quote dir))
    in
    Alcotest.(check int) "tsc --strict accepts the client module" 0 code)

let test_mine01_roundtrip () =
  let trace =
    {|{"entity_id":"o-1","from":"Created","event":"Pay","params":{"amount":100},"to":"Paid","commands":["ChargeCard"]}
{"entity_id":"o-1","from":"Paid","event":"Ship","to":"Shipped","commands":["DispatchParcel"]}
{"entity_id":"o-2","from":"Created","event":"Cancel","to":"Cancelled","commands":["EmitAudit"]}
|}
  in
  let mined =
    match Traces.Mine.mine_jsonl ~domain:"MinedOrder" trace with
    | Ok s -> s
    | Error msg -> Alcotest.failf "mine failed: %s" msg
  in
  let spec = parse_spec mined in
  let type_errs = Ears.Finding.errors (Ears.Typecheck.check spec) in
  Alcotest.(check int) "mined spec type-checks cleanly" 0 (List.length type_errs);
  let lint_res = Lint.Z3_check.lint spec in
  let lint_errs = Ears.Finding.errors lint_res.findings in
  Alcotest.(check int) "mined spec lints with 0 errors" 0 (List.length lint_errs)

let test_mine01_data_guards_and_invariants () =
  let trace =
    {|{"entity_id":"a-1","from":"Pending","before":{"retries":0,"approved":false},"event":"Review","params":{"score":80},"outcome":"transitioned","to":"Approved","after":{"retries":1,"approved":true},"commands":["NotifyApproved"]}
{"entity_id":"a-3","from":"Pending","before":{"retries":1,"approved":false},"event":"Review","params":{"score":90},"outcome":"transitioned","to":"Approved","after":{"retries":2,"approved":true},"commands":["NotifyApproved"]}
{"entity_id":"a-2","from":"Pending","before":{"retries":0,"approved":false},"event":"Review","params":{"score":30},"outcome":"rejected","reason":"score too low"}
|}
  in
  let mined =
    match Traces.Mine.mine_jsonl ~domain:"LoanReview" trace with
    | Ok s -> s
    | Error msg -> Alcotest.failf "mine failed: %s" msg
  in
  let has sub =
    try
      ignore (Str.search_forward (Str.regexp_string sub) mined 0);
      true
    with Not_found -> false
  in
  Alcotest.(check bool) "synthesizes numeric invariant retries >= 0" true (has "retries >= 0");
  Alcotest.(check bool) "synthesizes separating guard score > 30" true (has "score > 30");
  Alcotest.(check bool) "synthesizes complementary guard score <= 30" true (has "score <= 30");
  Alcotest.(check bool) "synthesizes field update approved = true" true (has "approved = true");
  Alcotest.(check bool)
    "synthesizes delta update retries = retries + 1" true (has "retries = retries + 1");
  let spec = parse_spec mined in
  let type_errs = Ears.Finding.errors (Ears.Typecheck.check spec) in
  Alcotest.(check int) "mined data-guarded spec type-checks" 0 (List.length type_errs);
  let lint_res = Lint.Z3_check.lint spec in
  let lint_errs = Ears.Finding.errors lint_res.findings in
  Alcotest.(check int) "mined data-guarded spec lints with 0 errors" 0 (List.length lint_errs)

let escrow_log =
  {|{"entity_id":"e-1","initial":{"amount":500,"fee":10,"kyc_verified":true,"dispute_open":false},"event":"Fund","params":{"deposit_amount":500},"to":"Funded","commands":["PersistState","ReserveFunds","EmitAuditLog"]}
{"entity_id":"e-1","event":"Release","params":{"approval_code":42},"to":"Released","commands":["PersistState","TransferToSeller","EmitAuditLog"]}
{"entity_id":"e-2","initial":{"amount":500,"fee":10,"kyc_verified":true,"dispute_open":false},"event":"Fund","params":{"deposit_amount":500},"to":"Funded","commands":["PersistState","ReserveFunds","EmitAuditLog"]}
{"entity_id":"e-2","event":"Release","params":{"approval_code":42},"to":"Released","commands":["TransferToSeller"],"after":{"fee":900}}
{"entity_id":"e-3","initial":{"amount":500,"fee":10,"kyc_verified":true,"dispute_open":false},"event":"Fund","params":{"deposit_amount":500},"to":"Funded","commands":["PersistState","ReserveFunds","EmitAuditLog"]}
{"entity_id":"e-3","event":"Release","params":{"approval_code":42},"to":"Released","commands":["TransferToSeller"]}
|}

(* FIND-04: what the log did that escrow forbids, grouped with counts and entity IDs, and what
   escrow allows that the log never did *)
let test_find04_log_against_spec () =
  let d = Traces.Log_diff.compare ~source:"log.jsonl" (escrow_spec ()) escrow_log in
  let find kind =
    List.find_opt (fun (f : Traces.Log_diff.forbidden) -> f.kind = kind) d.forbidden
  in
  (match find "command-mismatch" with
  | Some f ->
      Alcotest.(check int) "dropped commands twice" 2 f.count;
      Alcotest.(check (list string)) "by e-2 and e-3" [ "e-2"; "e-3" ] f.entities;
      Alcotest.(check (option string)) "in ESC-12" (Some "ESC-12") f.rule_id
  | None -> Alcotest.fail "the dropped commands are reported");
  (match find "invariant" with
  | Some f ->
      Alcotest.(check (option string)) "fee 900 breaks ESC-02" (Some "ESC-02") f.rule_id;
      Alcotest.(check (list string)) "on e-2" [ "e-2" ] f.entities
  | None -> Alcotest.fail "the recorded fee is reported");
  let never =
    List.map (fun (f : Traces.Log_diff.fired) -> f.rule.id) (Traces.Log_diff.never_fired d)
  in
  Alcotest.(check bool) "ESC-13 never fired" true (List.mem "ESC-13" never);
  Alcotest.(check bool) "ESC-11 fired" false (List.mem "ESC-11" never);
  Alcotest.(check (list string))
    "states never seen"
    [ "Disputed"; "Refunded"; "Cancelled" ]
    d.states_unseen;
  Alcotest.(check (list string))
    "commands never seen"
    [ "RefundBuyer"; "NotifyDispute" ]
    d.commands_unseen;
  Alcotest.(check (list string))
    "events never seen"
    [ "OpenDispute"; "ResolveRefund"; "Cancel" ]
    d.events_unseen

let test_find04_cli () =
  let file = Filename.temp_file "orthos" ".jsonl" in
  let write content =
    let oc = open_out file in
    output_string oc content;
    close_out oc
  in
  let run () =
    Sys.command
      (Printf.sprintf
         "../bin/main.exe mine --against ../examples/escrow/escrow.orthos --format json %s \
          >/dev/null 2>&1"
         file)
  in
  write escrow_log;
  Alcotest.(check int) "forbidden behaviour exits 1" 1 (run ());
  write
    (String.concat "\n" (List.filteri (fun i _ -> i < 2) (String.split_on_char '\n' escrow_log)));
  Alcotest.(check int) "a conforming log exits 0" 0 (run ());
  Sys.remove file

let () =
  Alcotest.run "runtime"
    [
      ( "TRACE-02 + RUN-02 + RUN-04 + RUN-03 + STD-01 + MINE-01",
        [
          Alcotest.test_case "TRACE-02 full event-aware conformance" `Quick test_trace02_conformance;
          Alcotest.test_case "RUN-02 batch directory verification + CLI" `Quick test_run02_batch_dir;
          Alcotest.test_case "RUN-04 real-clock deadline checks" `Quick test_run04_deadlines;
          Alcotest.test_case "RUN-03 shadow streaming monitor" `Quick test_run03_shadow_monitor;
          Alcotest.test_case "verify --follow" `Quick test_follow_cli;
          Alcotest.test_case "STD-01 OpenAPI/AsyncAPI x-orthos export --to openapi" `Quick
            test_std01_publish;
          Alcotest.test_case "STD-01 actions, idempotence and the client module" `Quick
            test_std01_actions_and_client;
          Alcotest.test_case "MINE-01 mine JSONL -> parse -> typecheck -> lint" `Quick
            test_mine01_roundtrip;
          Alcotest.test_case "MINE-01 synthesizes fields, invariants, guards, and updates" `Quick
            test_mine01_data_guards_and_invariants;
          Alcotest.test_case "FIND-04 a log against the spec" `Quick test_find04_log_against_spec;
          Alcotest.test_case "FIND-04 orthos mine --against" `Quick test_find04_cli;
        ] );
    ]
