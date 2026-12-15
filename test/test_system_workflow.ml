(* The workflow on system files: [orthos doc --as review], [orthos diff] and
   [orthos lock] / [lock --check] *)

open System_fixtures

(* [orthos doc --as review file.system]: components, invariants with their
   evidence, rules by event and the event × component table; a violation
   is listed with its path, and the exit status says so *)
let test_review () =
  let system = Filename.concat refunds_dir "refunds.system" in
  let code, out, _ = Test_util.run [ "doc"; "--as"; "review"; system ] in
  Alcotest.(check int) "exit" 0 code;
  List.iter
    (fun sub -> Alcotest.(check bool) sub true (Test_util.contains sub out))
    [
      "# Refunds — system review";
      "4 invariants, 4 proved for any number of members";
      "| `refunds` | `Refund` (`./refund.orthos`) | many, by String | `payments` (via payment) |";
      "*proved for any number of refunds*";
      "**refunds.payment** each member names the parent it was created on";
      "### IssueRefund(id: String, p: String, amount: Int)";
      "| `IssueRefund` | Refunded | create, Issue |";
    ];
  let code, out, _ = Test_util.run [ "doc"; "--as"; "review"; "--format"; "json"; system ] in
  Alcotest.(check int) "json exit" 0 code;
  let json = Yojson.Safe.from_string out in
  let open Yojson.Safe.Util in
  let ps92 =
    List.find (fun i -> member "id" i = `String "PS-92") (to_list (member "invariants" json))
  in
  Alcotest.(check int) "one member" 1 (to_int (member "members" ps92));
  Alcotest.(check string) "proved" "proved" (to_string (member "level" (member "level" ps92)));
  Alcotest.(check (list string))
    "for any number of" [ "payments"; "refunds" ]
    (List.map to_string (to_list (member "for_any_number_of" ps92)));
  let violated = shop ~invariants:"\n[S-92] Every i in items shall have i.seen < hub.level.\n" () in
  let code, out, _ = Test_util.run [ "doc"; "--as"; "review"; violated ] in
  Alcotest.(check int) "violation exit" 1 code;
  Alcotest.(check bool)
    "the finding" true
    (Test_util.contains "`system-invariant-violation` `S-92`" out);
  Alcotest.(check bool) "its path" true (Test_util.contains "AddItem" out);
  (* A spec command refuses a system file, naming the commands that take one *)
  let code, _, err = Test_util.run [ "doc"; system ] in
  Alcotest.(check bool) "doc refuses" true (code <> 0);
  Alcotest.(check bool)
    "says why" true
    (Test_util.contains "this is a system file, not a spec: `orthos doc` takes a spec" err)

(* [orthos diff old.system new.system]: the changes, and each old invariant
   settled on the new system; a change that breaks one fails, with its path *)
let test_diff () =
  let old_file = Filename.concat refunds_dir "refunds.system" in
  let code, out, _ = Test_util.run [ "diff"; old_file; old_file ] in
  Alcotest.(check int) "same: exit" 0 code;
  Alcotest.(check bool)
    "same: no change" true
    (Test_util.contains "0 changes · no invariant weakened" out);
  let edit f text =
    match f with
    | "refunds.system" ->
        drop_capture_check text
        |> replace ~sub:"[PS-93] Every p in payments" ~by:"[PS-94] Every p in payments"
    | "payment.orthos" -> refund_past_capture text
    | _ -> text
  in
  let new_file = refunds ~edit () in
  let code, out, err = Test_util.run [ "diff"; old_file; new_file ] in
  Alcotest.(check int) "weakened: exit" 1 code;
  Alcotest.(check bool) "says so" true (Test_util.contains "the change weakens PS-92" err);
  List.iter
    (fun sub -> Alcotest.(check bool) sub true (Test_util.contains sub out))
    [
      "changed member spec **Payment**";
      "changed rule **PS-20**";
      "removed invariant **PS-93**";
      "added invariant **PS-94**";
      "now: *broken: the new system reaches a state that breaks it*";
      "IssueRefund";
    ];
  let code, _, _ = Test_util.run [ "diff"; "--allow-weakening"; old_file; new_file ] in
  Alcotest.(check int) "allowed: exit" 0 code;
  let code, out, _ = Test_util.run [ "diff"; "--format"; "json"; old_file; new_file ] in
  Alcotest.(check int) "json: exit" 1 code;
  let open Yojson.Safe.Util in
  let weakened = List.map to_string (to_list (member "weakened" (Yojson.Safe.from_string out))) in
  Alcotest.(check bool) "json: PS-92 weakened" true (List.mem "PS-92" weakened);
  Alcotest.(check bool) "PS-90 still holds" false (List.mem "PS-90" weakened);
  let code, _, err =
    Test_util.run [ "diff"; old_file; Filename.concat refunds_dir "payment.orthos" ]
  in
  Alcotest.(check int) "one of each: exit" 2 code;
  Alcotest.(check bool) "one of each: says so" true (Test_util.contains "not one of each" err)

(* [orthos lock file.system] snapshots the system and the files it reads;
   [lock --check] settles each locked invariant, as locked, on the system as
   it is now *)
let test_locks () =
  let system = refunds () in
  let dir = Filename.dirname system in
  let code, _, err = Test_util.run [ "lock"; system; "PS-20"; "--all-safety" ] in
  Alcotest.(check int) "lock: exit" 0 code;
  Alcotest.(check bool) "lock: says what" true (Test_util.contains "5 rules locked" err);
  let code, _, _ = Test_util.run [ "lock"; "--check"; system ] in
  Alcotest.(check int) "intact: exit" 0 code;
  let code, _, _ = Test_util.run [ "lock"; system; "PS-99" ] in
  Alcotest.(check int) "unknown ID: exit" 2 code;
  (* Break the member spec and drop the system's check: the locked rule
     changed, PS-92 broken *)
  let rewrite name f =
    let file = Filename.concat dir name in
    let text = f (read file) in
    Out_channel.with_open_bin file (fun oc -> output_string oc text)
  in
  rewrite "refunds.system" drop_capture_check;
  rewrite "payment.orthos" refund_past_capture;
  let code, out, _ = Test_util.run [ "lock"; "--check"; "--format"; "json"; system ] in
  Alcotest.(check int) "violated: exit" 1 code;
  let open Yojson.Safe.Util in
  let violations =
    List.filter_map
      (fun f ->
        if member "kind" f = `String "locked-rule-violation" then
          Some (List.map to_string (to_list (member "rules" f)))
        else None)
      (to_list (member "findings" (Yojson.Safe.from_string out)))
  in
  Alcotest.(check bool) "PS-20 changed" true (List.mem [ "PS-20" ] violations);
  Alcotest.(check bool) "PS-92 broken" true (List.mem [ "PS-92" ] violations);
  Alcotest.(check bool) "PS-90 holds" false (List.mem [ "PS-90" ] violations);
  let code, _, _ = Test_util.run [ "lock"; system ] in
  Alcotest.(check int) "relock refused" 1 code;
  let code, _, _ = Test_util.run [ "lock"; "--accept-changes"; system ] in
  Alcotest.(check int) "accepted: exit" 0 code;
  (* The changed rule is the new baseline; the system still breaks PS-92 *)
  let code, _, err = Test_util.run [ "lock"; "--check"; system ] in
  Alcotest.(check int) "after acceptance: exit" 1 code;
  Alcotest.(check bool) "PS-20 accepted" false (Test_util.contains "rule PS-20 was changed" err);
  Alcotest.(check bool)
    "PS-92 still broken" true
    (Test_util.contains "invariant PS-92, as locked" err)

let () =
  Alcotest.run "system workflow"
    [
      ( "cli",
        [
          Alcotest.test_case "review" `Quick test_review;
          Alcotest.test_case "diff" `Quick test_diff;
          Alcotest.test_case "locks" `Quick test_locks;
        ] );
    ]
