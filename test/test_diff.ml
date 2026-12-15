(* The semantic diff: guards compared with witnesses, equivalent rewrites
   recognised, weakened and strengthened safety rules, changed cells,
   rules matched by signature, evidence and reachability changes, the
   rendered documents and the command's exit status *)

module D = Diff
module F = Ears.Finding

let wallet =
  {|domain Wallet {
  entity Wallet { balance: Int, frozen: Bool }
  states { Open, Frozen, Closed }
  initial Open where balance == 0 and not frozen
  terminal Closed
  events { Deposit(amount: Int), Withdraw(amount: Int), Freeze, Close }
  commands { Credit(amount: Int), Debit(amount: Int) }
}

[W-01] Every Wallet shall have balance >= 0.
[W-02] While in Frozen, Wallet shall have frozen.
[W-03] While in Closed, a Wallet shall not emit Credit, Debit.

[W-04] When Deposit(amount) occurs,
       if status == Open and amount > 0,
       the system shall stay in Open
       and set balance = balance + amount
       and emit Credit(amount).

[W-05] When Withdraw(amount) occurs,
       if status == Open and amount > 0 and amount <= balance,
       the system shall stay in Open
       and set balance = balance - amount
       and emit Debit(amount).

[W-06] When Withdraw(amount) occurs,
       if status == Open and amount <= 0,
       the system shall reject with "a withdrawal must be positive".

[W-07] When Deposit(amount) occurs,
       if status == Open and amount <= 0,
       the system shall reject with "a deposit must be positive".

[W-08] When Freeze() occurs,
       if status == Open,
       the system shall transition to Frozen
       and set frozen = true.

[W-09] When Close() occurs,
       if status == Open and balance == 0,
       the system shall transition to Closed.
|}

(* [source] with each [(sub, by)] replaced once; a [sub] that is not there
   is a broken test *)
let edit source edits =
  List.fold_left
    (fun s (sub, by) ->
      let n = String.length sub in
      let rec find i =
        if i + n > String.length s then Alcotest.failf "edit: %S not found" sub
        else if String.sub s i n = sub then i
        else find (i + 1)
      in
      let i = find 0 in
      String.sub s 0 i ^ by ^ String.sub s (i + n) (String.length s - i - n))
    source edits

let parse source =
  match Ears.Parse.spec_of_string source with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

let diff ?(depth = Smt.Bmc.default_depth) old_source new_source =
  D.compare ~depth ~proof_timeout_ms:Smt.Chc.default_timeout_ms
    ~proof_budget_ms:Lint.Z3_check.default_proof_budget_ms (parse old_source) (parse new_source)

let matched (t : D.t) id =
  match
    List.find_map
      (function
        | D.Rule_matched m when m.old_rule.id = id -> Some m
        | Rule_matched _ | Rule_added _ | Rule_removed _ -> None)
      t.rules
  with
  | Some m -> m
  | None -> Alcotest.failf "no matched rule %s" id

let value w name =
  match List.assoc_opt name w with
  | Some v -> v
  | None -> Alcotest.failf "witness %s has no %s" (F.string_of_witness w) name

let int_of w name =
  match value w name with F.Int n -> n | v -> Alcotest.failf "%s = %s" name (F.string_of_value v)

let check_strings = Alcotest.(check (list string))

(* --- Guards --- *)

let test_wider_guard () =
  let t =
    diff wallet
      (edit wallet
         [
           ( "if status == Open and amount > 0,\n\
             \       the system shall stay in Open\n\
             \       and set balance = balance + amount",
             "if status == Open and amount >= 0,\n\
             \       the system shall stay in Open\n\
             \       and set balance = balance + amount" );
         ])
  in
  match (matched t "W-04").guard with
  | Some (Wider w) ->
      (* the one newly admitted deposit is zero, in Open *)
      Alcotest.(check int) "amount" 0 (int_of w "amount");
      Alcotest.(check string) "status" "Open" (F.string_of_value (value w "status"))
  | _ -> Alcotest.fail "expected a wider guard"

let test_narrower_guard () =
  let t =
    diff wallet
      (edit wallet
         [
           ( "if status == Open and amount > 0 and amount <= balance",
             "if status == Open and amount > 0 and amount < balance" );
         ])
  in
  match (matched t "W-05").guard with
  | Some (Narrower w) ->
      (* a withdrawal of the whole balance is no longer admitted *)
      Alcotest.(check int) "amount = balance" (int_of w "balance") (int_of w "amount");
      Alcotest.(check bool) "positive" true (int_of w "amount" > 0)
  | _ -> Alcotest.fail "expected a narrower guard"

let test_different_guard () =
  let t =
    diff wallet
      (edit wallet
         [
           ( "if status == Open and amount > 0,\n\
             \       the system shall stay in Open\n\
             \       and set balance = balance + amount",
             "if status == Open and amount > 0 and amount != 5 or status == Open and amount == -1,\n\
             \       the system shall stay in Open\n\
             \       and set balance = balance + amount" );
         ])
  in
  match (matched t "W-04").guard with
  | Some (Different { admitted; excluded }) ->
      Alcotest.(check int) "admitted" (-1) (int_of admitted "amount");
      Alcotest.(check int) "excluded" 5 (int_of excluded "amount")
  | _ -> Alcotest.fail "expected a different guard"

(* Written differently, the same behaviour: unchanged, though rewritten *)
let test_equivalent_rewrite () =
  let t =
    diff wallet
      (edit wallet
         [
           ( "if status == Open and amount > 0,\n\
             \       the system shall stay in Open\n\
             \       and set balance = balance + amount",
             "if not (amount <= 0) and status != Frozen and status != Closed,\n\
             \       the system shall transition to Open\n\
             \       and set balance = amount + balance" );
         ])
  in
  let m = matched t "W-04" in
  Alcotest.(check bool) "unchanged" true (D.unchanged m);
  Alcotest.(check bool) "rewritten" true (m.old_rule.kind <> m.new_rule.kind);
  Alcotest.(check int) "no cell changed" 0 (List.length t.cells);
  Alcotest.(check bool) "no weakening" false (D.weakens t);
  let md = Reports.Diff_report.to_markdown ~old_file:"a" ~new_file:"b" t in
  Alcotest.(check bool)
    "listed as rewritten" true
    (Test_util.contains "**W-04** rewritten, same behaviour" md)

let test_effect_changes () =
  let t =
    diff wallet
      (edit wallet
         [
           ( "and set balance = balance + amount\n       and emit Credit(amount).",
             "and set balance = balance + amount + 0\n       and emit Credit(amount + 1)." );
           ( "the system shall transition to Closed.",
             "the system shall transition to Frozen\n       and set frozen = true." );
         ])
  in
  let md = Reports.Diff_report.to_markdown ~old_file:"a" ~new_file:"b" t in
  Alcotest.(check bool)
    "summary" true
    (Test_util.contains "**no safety rule weakened · 2 rules changed" md);
  let effects id = (matched t id).effects in
  (* [balance + amount + 0] computes the same *)
  (match effects "W-04" with
  | [ D.Emits_changed _ ] -> ()
  | es ->
      Alcotest.failf "W-04: expected only the emission to change, got %d changes" (List.length es));
  match effects "W-09" with
  | [
   D.Target_changed { before = Goto "Closed"; after = Goto "Frozen" };
   D.Update_changed { field = "frozen"; before = None; after = Some _ };
  ] ->
      ()
  | es -> Alcotest.failf "W-09: got %d changes" (List.length es)

(* --- Matching --- *)

let test_renamed_rule_matched_by_signature () =
  let t = diff wallet (edit wallet [ ("[W-08]", "[W-80]") ]) in
  let m = matched t "W-08" in
  Alcotest.(check string) "new ID" "W-80" m.new_rule.id;
  Alcotest.(check bool) "by signature" true m.by_signature;
  Alcotest.(check bool) "unchanged" true (D.unchanged m);
  Alcotest.(check bool)
    "neither added nor removed" true
    (List.for_all
       (function D.Rule_matched _ -> true | Rule_added _ | Rule_removed _ -> false)
       t.rules)

let test_added_and_removed () =
  let t =
    diff wallet
      (edit wallet
         [
           ( "[W-09] When Close() occurs,\n\
             \       if status == Open and balance == 0,\n\
             \       the system shall transition to Closed.",
             "[W-10] When Close() occurs,\n\
             \       if status == Frozen and balance == 0,\n\
             \       the system shall transition to Closed." );
         ])
  in
  check_strings "removed" [ "W-09" ]
    (List.filter_map
       (function D.Rule_removed r -> Some r.id | Rule_added _ | Rule_matched _ -> None)
       t.rules);
  check_strings "added" [ "W-10" ]
    (List.filter_map
       (function D.Rule_added r -> Some r.id | Rule_removed _ | Rule_matched _ -> None)
       t.rules)

(* --- Cells --- *)

let test_cell_reject_to_transition () =
  let t =
    diff wallet
      (edit wallet
         [
           ( "if status == Open and amount > 0,\n\
             \       the system shall stay in Open\n\
             \       and set balance = balance + amount",
             "if status == Open and amount >= 0,\n\
             \       the system shall stay in Open\n\
             \       and set balance = balance + amount" );
         ])
  in
  match t.cells with
  | [ c ] ->
      Alcotest.(check string) "state" "Open" c.state;
      Alcotest.(check string) "event" "Deposit" c.event;
      Alcotest.(check bool)
        "was rejected by W-07" true
        (c.before = D.Rejected && c.before_rule = Some "W-07");
      Alcotest.(check bool)
        "now moves by W-04" true
        (c.after = D.Moves_to "Open" && c.after_rule = Some "W-04");
      Alcotest.(check int) "witness" 0 (int_of c.witness "amount")
  | cs -> Alcotest.failf "expected one cell change, got %d" (List.length cs)

(* --- Safety --- *)

let verdicts (t : D.t) id =
  List.filter_map (fun (c : D.safety_change) -> if c.id = id then Some c.verdict else None) t.safety

let test_weakened_invariant () =
  let t = diff wallet (edit wallet [ ("balance >= 0.", "balance >= -10.") ]) in
  check_strings "weakened" [ "W-01" ] (D.weakened t);
  match verdicts t "W-01" with
  | [ D.Weakened { allowed; witness } ] ->
      let b = int_of witness "balance" in
      Alcotest.(check bool) "a balance the old spec forbade" true (b < 0 && b >= -10);
      Alcotest.(check (option string)) "described" (Some "balance <= -1") allowed
  | _ -> Alcotest.fail "expected W-01 weakened"

let test_removed_invariant () =
  let t =
    diff wallet (edit wallet [ ("[W-02] While in Frozen, Wallet shall have frozen.\n", "") ])
  in
  check_strings "weakened" [ "W-02" ] (D.weakened t);
  match t.safety with
  | [ { id = "W-02"; after = None; verdict = Weakened { witness; _ }; _ } ] ->
      Alcotest.(check string) "status" "Frozen" (F.string_of_value (value witness "status"));
      Alcotest.(check string) "frozen" "false" (F.string_of_value (value witness "frozen"))
  | _ -> Alcotest.fail "expected W-02 removed and weakened"

let test_strengthened_invariant () =
  let t =
    diff wallet
      (edit wallet [ ("balance >= 0.", "balance >= 0 and (status != Closed or balance == 0).") ])
  in
  check_strings "nothing weakened" [] (D.weakened t);
  match verdicts t "W-01" with
  | [ D.Strengthened { forbidden; witness } ] ->
      Alcotest.(check string)
        "a closed wallet" "Closed"
        (F.string_of_value (value witness "status"));
      Alcotest.(check bool) "with money" true (int_of witness "balance" > 0);
      Alcotest.(check (option string))
        "described" (Some "status == Closed and balance != 0") forbidden
  | _ -> Alcotest.fail "expected W-01 strengthened"

(* Rewritten but equivalent, or moved into another rule: restated, not
   weakened *)
let test_restated_invariant () =
  let t = diff wallet (edit wallet [ ("balance >= 0.", "not (balance < 0).") ]) in
  check_strings "nothing weakened" [] (D.weakened t);
  (match verdicts t "W-01" with
  | [ D.Restated ] -> ()
  | _ -> Alcotest.fail "expected W-01 restated");
  let t =
    diff wallet
      (edit wallet
         [
           ( "[W-01] Every Wallet shall have balance >= 0.",
             "[W-11] Every Wallet shall have balance >= 0 and balance + 1 > 0." );
         ])
  in
  check_strings "a rename is no weakening" [] (D.weakened t)

let test_forbidden_emission_removed () =
  let t =
    diff wallet
      (edit wallet
         [
           ( "[W-03] While in Closed, a Wallet shall not emit Credit, Debit.",
             "[W-03] While in Closed, a Wallet shall not emit Debit." );
         ])
  in
  check_strings "weakened" [ "W-03" ] (D.weakened t);
  match verdicts t "W-03" with
  | [ D.Weakened { allowed; witness } ] ->
      Alcotest.(check (option string)) "what" (Some "emit Credit in Closed") allowed;
      (* no rule emits Credit in Closed yet *)
      Alcotest.(check int) "no witness" 0 (List.length witness)
  | _ -> Alcotest.fail "expected W-03 weakened"

(* --- Evidence and reachability --- *)

let test_evidence_change () =
  (* Withdrawals no longer check the balance: W-01 goes from proved to
     violated, though no safety rule's text changed *)
  let t =
    diff wallet
      (edit wallet
         [
           ( "if status == Open and amount > 0 and amount <= balance",
             "if status == Open and amount > 0" );
         ])
  in
  (match List.find_opt (fun (e : D.evidence_change) -> e.subject = Rule "W-01") t.evidence with
  | Some { before = Some (F.Proved _); after = Some F.Violated; _ } -> ()
  | _ -> Alcotest.fail "expected W-01 proved -> violated");
  check_strings "weakened by evidence" [ "W-01" ] (D.weakened t)

let test_reachability () =
  let t =
    diff wallet
      (edit wallet
         [
           ( "if status == Open and balance == 0,\n       the system shall transition to Closed.",
             "if status == Open and balance == 0 and frozen,\n\
             \       the system shall transition to Closed." );
         ])
  in
  match t.reachability with
  | [ D.Newly_unreachable { state = "Closed"; path } ] ->
      Alcotest.(check int) "the old path" 1 (List.length path.steps)
  | _ -> Alcotest.fail "expected Closed newly unreachable"

(* --- Interface --- *)

let test_interface () =
  let t =
    diff wallet
      (edit wallet
         [
           ( "entity Wallet { balance: Int, frozen: Bool }",
             "entity Wallet { balance: Int, locked: Bool }" );
           ("set frozen = true", "set locked = true");
           ("Wallet shall have frozen.", "Wallet shall have locked.");
           ( "initial Open where balance == 0 and not frozen",
             "initial Open where balance == 0 and not locked" );
           ("states { Open, Frozen, Closed }", "states { Open, Frozen, Closed, Archived }");
           ("Withdraw(amount: Int), Freeze", "Withdraw(amount: Int), Freeze(reason: String)");
           ( "Credit(amount: Int), Debit(amount: Int) }",
             "Credit(amount: Int) acquires hold, Debit(amount: Int) replies Close releases all \
              hold }" );
           ("events { Deposit(amount: Int),", "events { Deposit(amount: Int) at-least-once,");
         ])
  in
  let changes = List.map (fun (c : D.interface_change) -> (c.name, c.delta)) t.interface in
  (* a renamed field is a removed one and an added one: never guessed *)
  Alcotest.(check bool)
    "frozen removed" true
    (List.assoc_opt "frozen" changes = Some (D.Removed "frozen: Bool"));
  Alcotest.(check bool)
    "locked added" true
    (List.assoc_opt "locked" changes = Some (D.Added "locked: Bool"));
  Alcotest.(check bool)
    "state added" true
    (List.assoc_opt "Archived" changes = Some (D.Added "Archived"));
  Alcotest.(check bool)
    "event changed" true
    (List.assoc_opt "Freeze" changes
    = Some (D.Changed { before = "Freeze"; after = "Freeze(reason: String)" }));
  Alcotest.(check bool)
    "replies declared" true
    (List.assoc_opt "Debit" changes
    = Some
        (D.Changed
           {
             before = "Debit(amount: Int)";
             after = "Debit(amount: Int) replies Close releases all hold";
           }));
  Alcotest.(check bool)
    "resource effects declared" true
    (List.assoc_opt "Credit" changes
    = Some
        (D.Changed { before = "Credit(amount: Int)"; after = "Credit(amount: Int) acquires hold" })
    );
  Alcotest.(check bool)
    "duplicate delivery declared" true
    (List.assoc_opt "Deposit" changes
    = Some
        (D.Changed { before = "Deposit(amount: Int)"; after = "Deposit(amount: Int) at-least-once" })
    );
  (* W-02 now constrains another field: the old constraint is gone *)
  check_strings "weakened" [ "W-02" ] (D.weakened t)

(* --- Documents and the command --- *)

let weakening = edit wallet [ ("balance >= 0.", "balance >= -10.") ]

let test_markdown () =
  let md =
    Reports.Diff_report.to_markdown ~old_file:"old.orthos" ~new_file:"new.orthos"
      (diff wallet weakening)
  in
  List.iter
    (fun s -> Alcotest.(check bool) s true (Test_util.contains s md))
    [
      "# Wallet — spec diff";
      "**WEAKENS 1 safety rule: W-01";
      "- ⚠ **this change WEAKENS W-01**: now allowed: `balance <= -1`, e.g. `balance = -1`";
      "  - was: `balance >= 0`";
      "  - now: `balance >= -10`";
    ]

module J = Yojson.Safe.Util

let test_json_shape () =
  let doc =
    Reports.Diff_report.to_json ~old_file:"old.orthos" ~new_file:"new.orthos"
      (diff wallet
         (edit weakening
            [
              ( "if status == Open and amount > 0,\n\
                \       the system shall stay in Open\n\
                \       and set balance = balance + amount",
                "if status == Open and amount >= 0,\n\
                \       the system shall stay in Open\n\
                \       and set balance = balance + amount" );
            ]))
  in
  Alcotest.(check int) "version" 1 J.(doc |> member "version" |> to_int);
  Alcotest.(check string) "command" "diff" J.(doc |> member "command" |> to_string);
  Alcotest.(check bool) "not ok" false J.(doc |> member "ok" |> to_bool);
  check_strings "weakened" [ "W-01" ] J.(doc |> member "weakened" |> to_list |> List.map to_string);
  let safety = List.hd J.(doc |> member "safety" |> to_list) in
  Alcotest.(check string) "verdict" "weakened" J.(safety |> member "verdict" |> to_string);
  Alcotest.(check string)
    "description" "balance <= -1"
    J.(safety |> member "description" |> to_string);
  (* witnesses are typed, as in the lint report *)
  let field = List.hd J.(safety |> member "witness" |> to_list) in
  Alcotest.(check string) "witness type" "int" J.(field |> member "type" |> to_string);
  let rule =
    List.find
      (fun r -> J.(r |> member "old" |> member "id" |> to_string) = "W-04")
      J.(doc |> member "rules" |> to_list)
  in
  Alcotest.(check string) "rule change" "changed" J.(rule |> member "change" |> to_string);
  Alcotest.(check string) "matched by" "id" J.(rule |> member "matched_by" |> to_string);
  Alcotest.(check string) "guard" "wider" J.(rule |> member "guard" |> member "change" |> to_string);
  Alcotest.(check bool)
    "admitted witness" true
    (J.(rule |> member "guard" |> member "admitted") <> `Null);
  let cell = List.hd J.(doc |> member "cells" |> to_list) in
  Alcotest.(check string)
    "before" "reject"
    J.(cell |> member "before" |> member "handling" |> to_string);
  Alcotest.(check string)
    "after" "transition"
    J.(cell |> member "after" |> member "handling" |> to_string);
  Alcotest.(check string)
    "after rule" "W-04"
    J.(cell |> member "after" |> member "rule" |> to_string);
  List.iter
    (fun key -> Alcotest.(check bool) key true (J.member key doc <> `Null))
    [ "interface"; "initial"; "evidence"; "reachability"; "gave_up"; "summary"; "depth" ]

let test_command_exit_status () =
  let old_path = Test_util.temp_spec wallet and new_path = Test_util.temp_spec weakening in
  let code, out, err = Test_util.run [ "diff"; old_path; new_path ] in
  Alcotest.(check int) "weakening fails" 1 code;
  Alcotest.(check bool) "document on stdout" true (Test_util.contains "WEAKENS W-01" out);
  Alcotest.(check bool) "says how to accept it" true (Test_util.contains "--allow-weakening" err);
  let code, _, _ = Test_util.run [ "diff"; "--allow-weakening"; old_path; new_path ] in
  Alcotest.(check int) "allowed" 0 code;
  let code, out, _ = Test_util.run [ "diff"; "--format"; "json"; old_path; old_path ] in
  Alcotest.(check int) "no change" 0 code;
  Alcotest.(check bool) "ok" true J.(Yojson.Safe.from_string out |> member "ok" |> to_bool);
  let code, _, _ = Test_util.run [ "diff"; old_path; Test_util.temp_spec "domain {" ] in
  Alcotest.(check int) "a spec that cannot be loaded" 2 code

(* The escrow without ESC-15 (cancelling an unfunded escrow) gains it: one
   rule added, and one cell that was unhandled now transitions *)
let test_escrow_example () =
  let current = In_channel.with_open_bin "../examples/escrow/escrow.orthos" In_channel.input_all in
  let start = Test_util.index_of "[ESC-15]" current in
  let stop = Test_util.index_of "\n\n" (String.sub current start (String.length current - start)) in
  let before =
    String.sub current 0 start
    ^ String.sub current (start + stop + 2) (String.length current - start - stop - 2)
  in
  let t = diff before current in
  check_strings "added" [ "ESC-15" ]
    (List.filter_map
       (function D.Rule_added r -> Some r.id | Rule_removed _ | Rule_matched _ -> None)
       t.rules);
  Alcotest.(check bool)
    "every other rule unchanged" true
    (List.for_all
       (function D.Rule_matched m -> D.unchanged m | Rule_added _ | Rule_removed _ -> true)
       t.rules);
  check_strings "nothing weakened" [] (D.weakened t);
  match t.cells with
  | [
   {
     state = "Created";
     event = "Cancel";
     before = Unhandled;
     after = Moves_to "Cancelled";
     after_rule = Some "ESC-15";
     _;
   };
  ] ->
      ()
  | _ -> Alcotest.fail "expected Created x Cancel to change from unhandled to a transition"

(* The README's sample is the escrow example with ESC-02 and ESC-11
   relaxed, and every line of it is real output *)
let test_readme_sample () =
  let readme = In_channel.with_open_bin "../README.md" In_channel.input_all in
  let from = Test_util.index_of "## The spec diff" readme in
  let rest = String.sub readme from (String.length readme - from) in
  let start = Test_util.index_of "```markdown\n" rest + String.length "```markdown\n" in
  let sample =
    String.sub rest start
      (Test_util.index_of "\n```" (String.sub rest start (String.length rest - start)))
  in
  let escrow = In_channel.with_open_bin "../examples/escrow/escrow.orthos" In_channel.input_all in
  let relaxed =
    edit escrow
      [
        ("fee >= 0 and fee < amount", "fee >= 0 and fee <= amount");
        ("deposit_amount == amount and kyc_verified,", "deposit_amount >= amount and kyc_verified,");
      ]
  in
  let md =
    Reports.Diff_report.to_markdown ~old_file:"escrow.orthos" ~new_file:"escrow-v2.orthos"
      (diff escrow relaxed)
  in
  List.iter
    (fun line -> if line <> "" then Alcotest.(check bool) line true (Test_util.contains line md))
    (String.split_on_char '\n' sample)

(* A spec compared with itself has no change, whatever it uses (enums,
   maps, sub-machines) *)
let test_examples_against_themselves () =
  let rec specs dir =
    Sys.readdir dir |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun name ->
        let path = Filename.concat dir name in
        if Sys.is_directory path then specs path
        else if Filename.check_suffix name ".orthos" then [ path ]
        else [])
  in
  List.iter
    (fun path ->
      (* Generous proof time: under a parallel test run the default budget can
         run out on one side only, which shows up as an evidence change *)
      let code, out, err =
        Test_util.run
          [
            "diff"; "--format"; "json"; "--proof-timeout"; "60"; "--proof-budget"; "300"; path; path;
          ]
      in
      Alcotest.(check int) (path ^ ": exit status " ^ err) 0 code;
      let doc = Yojson.Safe.from_string out in
      List.iter
        (fun key ->
          Alcotest.(check int) (path ^ ": " ^ key) 0 (List.length J.(doc |> member key |> to_list)))
        [ "interface"; "cells"; "safety"; "evidence"; "reachability"; "gave_up" ];
      Alcotest.(check bool)
        (path ^ ": rules") true
        (List.for_all
           (fun r -> J.(r |> member "change" |> to_string) = "unchanged")
           J.(doc |> member "rules" |> to_list)))
    (specs "../examples")

(* --- Lost guarantees --- *)

let contains = Test_util.contains

let escrow_source () =
  In_channel.with_open_bin "../examples/escrow/escrow.orthos" In_channel.input_all

let test_lost_unstated_guarantee () =
  let old = escrow_source () in
  (* opening a dispute no longer leaves Funded *)
  let t =
    diff old
      (edit old
         [
           ( "the system shall transition to Disputed\n         and set dispute_open = true",
             "the system shall stay\n         and set dispute_open = true" );
         ])
  in
  match t.lost_guarantees with
  | [ f ] ->
      Alcotest.(check string)
        "the kind" "unstated-guarantee-lost"
        (Ears.Finding.string_of_kind f.kind);
      Alcotest.(check bool)
        "names the fact" true
        (contains "`while in Funded, not dispute_open`" f.message);
      Alcotest.(check bool)
        "says it was unstated" true
        (contains "though no rule stated it" f.message);
      Alcotest.(check (list string))
        "the path" [ "Fund"; "OpenDispute" ]
        (List.map (fun (s : Ears.Finding.step) -> s.event) (Option.get f.counterexample).steps)
  | fs -> Alcotest.failf "expected one lost guarantee, got %d" (List.length fs)

let counter limit invariant =
  Printf.sprintf
    {|domain Counter {
  entity Counter { n: Int }
  states { Low, High }
  initial Low where n == 0
  events { Up, Top }
  commands { Log }
}
%s
[C-02] When Up occurs, if status == Low and n < %d, the system shall stay and set n = n + 1.
[C-03] When Top occurs, if status == Low, the system shall transition to High and emit Log.
|}
    invariant limit

let test_lost_stated_invariant () =
  let t = diff (counter 3 "[C-01] Every Counter shall have n <= 3.") (counter 5 "") in
  match t.lost_guarantees with
  | [ f ] ->
      Alcotest.(check (list string)) "the old invariant" [ "C-01" ] f.rule_ids;
      Alcotest.(check bool) "no longer stated" true (contains "no longer states it" f.message)
  | fs -> Alcotest.failf "expected one lost guarantee, got %d" (List.length fs)

let test_nothing_lost () =
  let old = escrow_source () in
  Alcotest.(check int) "the same spec" 0 (List.length (diff old old).lost_guarantees);
  (* still stated, now broken: lint reports the violation, not diff *)
  let t =
    diff
      (counter 3 "[C-01] Every Counter shall have n <= 3.")
      (counter 5 "[C-01] Every Counter shall have n <= 3.")
  in
  Alcotest.(check int) "a stated invariant is lint's" 0 (List.length t.lost_guarantees);
  (* a wider guard that keeps every fact *)
  let t = diff (counter 3 "") (counter 3 "[C-09] Every Counter shall have n >= 0.") in
  Alcotest.(check int) "nothing broken" 0 (List.length t.lost_guarantees)

let test_lost_in_outputs () =
  let old = escrow_source () in
  let t =
    diff old
      (edit old
         [
           ( "the system shall transition to Disputed\n         and set dispute_open = true",
             "the system shall stay\n         and set dispute_open = true" );
         ])
  in
  let md = Reports.Diff_report.to_markdown ~old_file:"a.orthos" ~new_file:"b.orthos" t in
  Alcotest.(check bool) "a Markdown section" true (contains "## Lost guarantees" md);
  Alcotest.(check bool) "counted in the summary" true (contains "1 guarantee lost" md);
  let json = Reports.Diff_report.to_json ~old_file:"a.orthos" ~new_file:"b.orthos" t in
  let open Yojson.Safe.Util in
  Alcotest.(check int) "in JSON" 1 (List.length (to_list (member "lost_guarantees" json)))

let () =
  Alcotest.run "orthos diff"
    [
      ( "guards",
        [
          Alcotest.test_case "wider" `Quick test_wider_guard;
          Alcotest.test_case "narrower" `Quick test_narrower_guard;
          Alcotest.test_case "different" `Quick test_different_guard;
          Alcotest.test_case "equivalent rewrite" `Quick test_equivalent_rewrite;
          Alcotest.test_case "effects" `Quick test_effect_changes;
        ] );
      ( "matching",
        [
          Alcotest.test_case "renamed ID, by signature" `Quick
            test_renamed_rule_matched_by_signature;
          Alcotest.test_case "added and removed" `Quick test_added_and_removed;
        ] );
      ("cells", [ Alcotest.test_case "reject to transition" `Quick test_cell_reject_to_transition ]);
      ( "safety",
        [
          Alcotest.test_case "weakened invariant" `Quick test_weakened_invariant;
          Alcotest.test_case "removed invariant" `Quick test_removed_invariant;
          Alcotest.test_case "strengthened invariant" `Quick test_strengthened_invariant;
          Alcotest.test_case "restated invariant" `Quick test_restated_invariant;
          Alcotest.test_case "forbidden emission removed" `Quick test_forbidden_emission_removed;
          Alcotest.test_case "evidence" `Quick test_evidence_change;
          Alcotest.test_case "reachability" `Quick test_reachability;
        ] );
      ("interface", [ Alcotest.test_case "declarations" `Quick test_interface ]);
      ( "lost guarantees",
        [
          Alcotest.test_case "an unstated guarantee" `Quick test_lost_unstated_guarantee;
          Alcotest.test_case "a removed invariant" `Quick test_lost_stated_invariant;
          Alcotest.test_case "nothing lost" `Quick test_nothing_lost;
          Alcotest.test_case "in Markdown and JSON" `Quick test_lost_in_outputs;
        ] );
      ( "output",
        [
          Alcotest.test_case "Markdown" `Quick test_markdown;
          Alcotest.test_case "JSON shape" `Quick test_json_shape;
          Alcotest.test_case "command and exit status" `Quick test_command_exit_status;
          Alcotest.test_case "escrow example" `Quick test_escrow_example;
          Alcotest.test_case "README sample" `Quick test_readme_sample;
          Alcotest.test_case "examples against themselves" `Slow test_examples_against_themselves;
        ] );
    ]
