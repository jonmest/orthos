(* Locked rules: `orthos lock` and `orthos lock --check` on specs in temporary
   directories, the lock file's failure modes, the review marker and the
   MCP tool *)

module J = Yojson.Safe.Util

let tank =
  {|domain Tank {
  entity Tank { level: Int }
  states { Open, Sealed }
  initial Open where level == 0
  events { Fill(amount: Int), Seal, Drain }
  commands { Alarm, Pump(amount: Int) }
}

[T-01] Every Tank shall have level >= 0.
[T-02] While in Sealed, a Tank shall not emit Pump.

[T-10] When Fill(amount) occurs,
       if status == Open and amount > 0 and level + amount <= 100,
       the system shall stay in Open
       and set level = level + amount
       and emit Pump(amount).

[T-11] When Fill(amount) occurs,
       if status == Open and (amount <= 0 or level + amount > 100),
       the system shall reject with "the fill must be positive and fit".

[T-12] When Seal occurs,
       if status == Open,
       the system shall transition to Sealed.

[T-13] When Seal occurs,
       if status == Sealed,
       the system shall ignore because "already sealed".

[T-14] When Drain occurs,
       if status == Open and level > 0,
       the system shall stay in Open
       and set level = 0
       and emit Alarm.

[T-15] When Drain occurs,
       if status == Sealed or level == 0,
       the system shall ignore because "nothing to drain".

[T-16] When Fill(amount) occurs,
       if status == Sealed,
       the system shall reject with "the tank is sealed".
|}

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

let write path content = Out_channel.with_open_bin path (fun oc -> output_string oc content)
let read path = In_channel.with_open_bin path In_channel.input_all
let contains = Test_util.contains

(* A directory with the spec in it, as [tank.orthos]: the spec's path and the
   lock file's default path *)
let in_dir f =
  let dir = Filename.temp_dir "orthos_lock" "" in
  let spec = Filename.concat dir "tank.orthos" in
  write spec tank;
  f ~dir ~spec ~lock:(Filename.concat dir "tank.lock.json")

let findings out = J.(Yojson.Safe.from_string out |> member "findings" |> to_list)
let kind f = J.(f |> member "kind" |> to_string)
let message f = J.(f |> member "message" |> to_string)
let rules f = J.(f |> member "rules" |> to_list |> List.map to_string)

(* Run lock --check with JSON output: exit status and findings *)
let check ?(args = []) spec =
  let code, out, _ = Test_util.run ([ "lock"; "--check"; "--format"; "json" ] @ args @ [ spec ]) in
  (code, findings out)

let lock_ok args =
  let code, _, err = Test_util.run ("lock" :: args) in
  Alcotest.(check int) ("lock " ^ String.concat " " args ^ ": " ^ err) 0 code

let violations fs = List.filter (fun f -> kind f = "locked-rule-violation") fs
let has_witness f = J.member "witness" f <> `Null

(* --- Passing and failing --- *)

let test_unrelated_edit_passes () =
  in_dir (fun ~dir:_ ~spec ~lock ->
      lock_ok [ spec; "T-01"; "T-10"; "T-02" ];
      Alcotest.(check bool) "the lock file is next to the spec" true (Sys.file_exists lock);
      let code, fs = check spec in
      Alcotest.(check int) "intact" 0 code;
      Alcotest.(check int) "no findings" 0 (List.length fs);
      (* a reworded reason, a comment and a new rule *)
      write spec
        (edit tank
           [
             ("\"already sealed\"", "\"sealing twice is harmless\"");
             ("[T-12] When Seal", "// the lid\n[T-12] When Seal");
           ]
        ^ "\n\
           [T-17] When Drain occurs,\n\
          \       if status == Open and level < 0,\n\
          \       the system shall reject with \"unreachable\".\n");
      let code, fs = check spec in
      Alcotest.(check int) "still intact" 0 code;
      Alcotest.(check int) "no findings" 0 (List.length fs);
      (* rewording a locked invariant without changing its meaning *)
      write spec (edit tank [ ("have level >= 0.", "have not (level < 0).") ]);
      let code, fs = check spec in
      Alcotest.(check int) "an equivalent rewrite" 0 code;
      Alcotest.(check int) "no findings" 0 (List.length fs))

let test_weakened_invariant_fails () =
  in_dir (fun ~dir:_ ~spec ~lock:_ ->
      lock_ok [ spec; "T-01" ];
      write spec (edit tank [ ("have level >= 0.", "have level >= -5.") ]);
      let code, fs = check spec in
      Alcotest.(check int) "fails" 1 code;
      match violations fs with
      | [ f ] ->
          Alcotest.(check (list string)) "names the rule" [ "T-01" ] (rules f);
          Alcotest.(check bool) "with a witness" true (has_witness f);
          let level =
            List.find
              (fun e -> J.(e |> member "name" |> to_string) = "level")
              J.(f |> member "witness" |> to_list)
          in
          Alcotest.(check bool)
            "a state the old rule forbade" true
            J.(level |> member "value" |> to_int < 0);
          Alcotest.(check bool) "says what changed" true (contains "weakened" (message f));
          Alcotest.(check int) "points at the rule's line" 9 J.(f |> member "line" |> to_int)
      | _ -> Alcotest.fail "expected one violation")

let test_changed_transition_fails () =
  in_dir (fun ~dir:_ ~spec ~lock:_ ->
      lock_ok [ spec; "T-10"; "T-12" ];
      (* the guard got wider *)
      write spec
        (edit tank
           [
             ( "level + amount <= 100,\n       the system shall stay",
               "level + amount <= 200,\n       the system shall stay" );
           ]);
      let code, fs = check spec in
      Alcotest.(check int) "a wider guard fails" 1 code;
      (match violations fs with
      | f :: _ ->
          Alcotest.(check bool) "T-10" true (List.mem "T-10" (rules f));
          Alcotest.(check bool) "with a witness" true (has_witness f)
      | [] -> Alcotest.fail "expected a violation");
      (* the target changed *)
      write spec
        (edit tank [ ("the system shall transition to Sealed.", "the system shall stay in Open.") ]);
      let code, fs = check spec in
      Alcotest.(check int) "another target fails" 1 code;
      Alcotest.(check (list string)) "T-12" [ "T-12" ] (List.concat_map rules (violations fs));
      (* an emitted command was dropped *)
      write spec
        (edit tank
           [
             ( "and set level = level + amount\n       and emit Pump(amount).",
               "and set level = level + amount." );
           ]);
      let code, fs = check spec in
      Alcotest.(check int) "another command fails" 1 code;
      Alcotest.(check bool)
        "mentions the emitted commands" true
        (List.exists (fun f -> contains "emits" (message f)) (violations fs));
      (* a narrower guard is a change too *)
      write spec
        (edit tank
           [ ("amount > 0 and level + amount <= 100,", "amount > 1 and level + amount <= 100,") ]);
      let code, _ = check spec in
      Alcotest.(check int) "a narrower guard fails" 1 code;
      (* a change to an unlocked rule is fine *)
      write spec
        (edit tank
           [
             ( "level > 0,\n       the system shall stay in Open\n       and set level = 0",
               "level > 1,\n       the system shall stay in Open\n       and set level = 0" );
           ]);
      let code, _ = check spec in
      Alcotest.(check int) "an unlocked rule" 0 code)

let test_removed_rule_fails () =
  in_dir (fun ~dir:_ ~spec ~lock:_ ->
      lock_ok [ spec; "T-02"; "T-13" ];
      write spec (edit tank [ ("[T-02] While in Sealed, a Tank shall not emit Pump.\n", "") ]);
      let code, fs = check spec in
      Alcotest.(check int) "a removed forbidden emission fails" 1 code;
      Alcotest.(check (list string)) "T-02" [ "T-02" ] (List.concat_map rules (violations fs));
      Alcotest.(check bool)
        "says removed" true
        (contains "removed" (message (List.hd (violations fs))));
      write spec
        (edit tank
           [
             ( "[T-13] When Seal occurs,\n\
               \       if status == Sealed,\n\
               \       the system shall ignore because \"already sealed\".\n",
               "" );
           ]);
      let code, fs = check spec in
      Alcotest.(check int) "a removed transition rule fails" 1 code;
      Alcotest.(check (list string)) "T-13" [ "T-13" ] (List.concat_map rules (violations fs)))

let test_strengthened_passes_with_note () =
  in_dir (fun ~dir:_ ~spec ~lock:_ ->
      lock_ok [ spec; "T-01" ];
      write spec (edit tank [ ("have level >= 0.", "have level >= 0 and level <= 100.") ]);
      let code, fs = check spec in
      Alcotest.(check int) "passes" 0 code;
      Alcotest.(check (list string)) "a note" [ "locked-rule-strengthened" ] (List.map kind fs);
      Alcotest.(check string) "severity" "note" J.(List.hd fs |> member "severity" |> to_string);
      Alcotest.(check bool) "with a witness" true (has_witness (List.hd fs));
      let code, _, err = Test_util.run [ "lock"; "--check"; spec ] in
      Alcotest.(check int) "text mode passes too" 0 code;
      Alcotest.(check bool) "and prints the note" true (contains "strengthened" err))

(* A flag of the other mode is a usage error, never ignored *)
let test_flags_of_the_other_mode () =
  in_dir (fun ~dir:_ ~spec ~lock ->
      List.iter
        (fun (args, flag) ->
          let code, _, err = Test_util.run (args @ [ spec ]) in
          Alcotest.(check bool) (flag ^ " is refused") true (code <> 0 && contains flag err))
        [
          ([ "lock"; "--check"; "--all-safety" ], "--all-safety");
          ([ "lock"; "--check"; "--accept-changes" ], "--accept-changes");
          ([ "lock"; "--base"; "HEAD" ], "--base");
          ([ "lock"; "--format"; "json" ], "--format");
        ];
      Alcotest.(check bool) "nothing written" false (Sys.file_exists lock))

let test_text_output () =
  in_dir (fun ~dir:_ ~spec ~lock:_ ->
      lock_ok [ spec; "T-01" ];
      write spec (edit tank [ ("have level >= 0.", "have level >= -5.") ]);
      let code, _, err = Test_util.run [ "lock"; "--check"; spec ] in
      Alcotest.(check int) "fails" 1 code;
      Alcotest.(check bool)
        "rule ID, kind and witness" true
        (contains "error[locked-rule-violation] T-01" err && contains "witness: level = -" err))

let test_json_report () =
  in_dir (fun ~dir:_ ~spec ~lock:_ ->
      lock_ok [ spec; "T-01"; "T-12" ];
      write spec
        (edit tank
           [
             ("have level >= 0.", "have level >= -5.");
             ("the system shall transition to Sealed.", "the system shall stay in Open.");
           ]);
      let code, out, err = Test_util.run [ "lock"; "--check"; "--format"; "json"; spec ] in
      Alcotest.(check int) "fails" 1 code;
      Alcotest.(check string) "nothing on stderr in JSON mode" "" err;
      let doc = Yojson.Safe.from_string out in
      Alcotest.(check string) "command" "lock" J.(doc |> member "command" |> to_string);
      Alcotest.(check bool) "not ok" false J.(doc |> member "ok" |> to_bool);
      Alcotest.(check int) "two errors" 2 J.(doc |> member "summary" |> member "errors" |> to_int);
      Alcotest.(check (list string))
        "each names its rule" [ "T-01"; "T-12" ]
        (List.concat_map rules (findings out)))

(* --- The lock file --- *)

let lock_error_of ?args spec =
  let code, fs = check ?args spec in
  Alcotest.(check int) "exit status" 2 code;
  match fs with
  | [ f ] ->
      Alcotest.(check string) "kind" "lock-file-error" (kind f);
      Alcotest.(check string) "severity" "error" J.(f |> member "severity" |> to_string);
      message f
  | _ -> Alcotest.fail "expected one lock-file-error"

let test_lock_file_errors () =
  in_dir (fun ~dir ~spec ~lock ->
      Alcotest.(check bool)
        "a missing lock file" true
        (contains "cannot be read" (lock_error_of spec));
      write lock "{ not json";
      Alcotest.(check bool) "not JSON" true (contains "not valid JSON" (lock_error_of spec));
      write lock {|{"version": 1}|};
      Alcotest.(check bool) "malformed" true (contains "malformed" (lock_error_of spec));
      write lock {|{"version": 7, "spec": "tank.orthos", "locked": [], "snapshot": ""}|};
      Alcotest.(check bool) "an unknown version" true (contains "version 7" (lock_error_of spec));
      write lock {|{"version": 1, "spec": "tank.orthos", "locked": [], "snapshot": "domain {"}|};
      Alcotest.(check bool)
        "an unparsable snapshot" true
        (contains "does not parse" (lock_error_of spec));
      write lock
        (Printf.sprintf
           {|{"version": 1, "spec": "tank.orthos", "locked": [{"id": "T-99", "text": "x"}], "snapshot": %s}|}
           (Yojson.Safe.to_string (`String tank)));
      Alcotest.(check bool)
        "a rule the snapshot lacks" true
        (contains "edited by hand" (lock_error_of spec));
      (* a good lock, edited by hand so its texts contradict the snapshot *)
      Sys.remove lock;
      lock_ok [ spec; "T-01" ];
      let good = read lock in
      write lock (edit good [ ("level >= 0", "level >= -100") ]);
      Alcotest.(check bool)
        "texts that contradict the snapshot" true
        (contains "edited by hand" (lock_error_of spec));
      (* the lock of another spec *)
      write lock (edit good [ ("\"tank.orthos\"", "\"other.orthos\"") ]);
      Alcotest.(check bool)
        "another spec's lock" true
        (contains "other.orthos" (lock_error_of spec));
      (* --lock names the file *)
      let named = Filename.concat dir "elsewhere.json" in
      Alcotest.(check bool)
        "a named lock that is missing" true
        (contains "elsewhere.json" (lock_error_of ~args:[ "--lock"; named ] spec));
      (* the text mode reports it without an exception *)
      let code, _, err = Test_util.run [ "lock"; "--check"; spec ] in
      Alcotest.(check int) "text mode" 2 code;
      Alcotest.(check bool)
        "a clean message" true
        (contains "ERROR: lock file" err && not (contains "exception" err)))

let test_lock_command () =
  in_dir (fun ~dir:_ ~spec ~lock ->
      let code, _, err = Test_util.run [ "lock"; spec ] in
      Alcotest.(check int) "nothing to lock" 2 code;
      Alcotest.(check bool) "says what to do" true (contains "--all-safety" err);
      let code, _, err = Test_util.run [ "lock"; spec; "T-01"; "NOPE-1" ] in
      Alcotest.(check int) "an unknown rule" 2 code;
      Alcotest.(check bool) "named" true (contains "NOPE-1" err);
      Alcotest.(check bool) "writes nothing" false (Sys.file_exists lock);
      lock_ok [ spec; "--all-safety" ];
      let text = read lock in
      Alcotest.(check bool)
        "the safety rules" true
        (contains "\"T-01\"" text && contains "\"T-02\"" text);
      Alcotest.(check bool) "not the transitions" false (contains "\"id\": \"T-10\"" text);
      lock_ok [ spec; "T-10" ];
      Alcotest.(check bool)
        "locking adds to the lock" true
        (contains "\"id\": \"T-10\"" (read lock) && contains "\"T-01\"" (read lock));
      let before = read lock in
      lock_ok [ spec; "T-10"; "--all-safety" ];
      Alcotest.(check string) "locking the same rules again changes nothing" before (read lock))

let test_lock_does_not_bless_a_change () =
  in_dir (fun ~dir:_ ~spec ~lock ->
      lock_ok [ spec; "T-01" ];
      let locked = read lock in
      write spec (edit tank [ ("have level >= 0.", "have level >= -5.") ]);
      let code, _, err = Test_util.run [ "lock"; spec; "T-10" ] in
      Alcotest.(check int) "refuses" 1 code;
      Alcotest.(check bool)
        "names the violation and the override" true
        (contains "locked-rule-violation" err && contains "--accept-changes" err);
      Alcotest.(check string) "the lock is untouched" locked (read lock);
      lock_ok [ "--accept-changes"; spec; "T-10" ];
      let code, fs = check spec in
      Alcotest.(check int) "the lock now takes the spec" 0 code;
      Alcotest.(check int) "no findings" 0 (List.length fs);
      (* a locked rule that no longer exists is dropped when a human accepts *)
      write spec (edit (read spec) [ ("[T-10]", "[T-20]") ]);
      lock_ok [ "--accept-changes"; spec; "T-01" ];
      let code, _ = check spec in
      Alcotest.(check int) "intact again" 0 code)

(* --- git: --base reads the lock from a revision --- *)

let git dir args =
  Sys.command
    (Filename.quote_command ~stdout:"/dev/null" ~stderr:"/dev/null" "git"
       ([
          "-C";
          dir;
          "-c";
          "user.email=t@example.com";
          "-c";
          "user.name=t";
          "-c";
          "commit.gpgsign=false";
        ]
       @ args))

let test_base_revision () =
  in_dir (fun ~dir ~spec ~lock:_ ->
      if git dir [ "init"; "-q" ] <> 0 then print_endline "git is not available: skipping"
      else (
        lock_ok [ spec; "T-01" ];
        ignore (git dir [ "add"; "." ]);
        Alcotest.(check int) "commit" 0 (git dir [ "commit"; "-q"; "-m"; "lock" ]);
        (* weaken the rule and re-baseline the lock in the same change *)
        write spec (edit tank [ ("have level >= 0.", "have level >= -5.") ]);
        lock_ok [ "--accept-changes"; spec; "T-01" ];
        let code, _ = check spec in
        Alcotest.(check int) "the edited lock lets it through" 0 code;
        let code, fs = check ~args:[ "--base"; "HEAD" ] spec in
        Alcotest.(check int) "the lock at HEAD does not" 1 code;
        Alcotest.(check (list string)) "T-01" [ "T-01" ] (List.concat_map rules (violations fs));
        let code, _, err = Test_util.run [ "lock"; "--check"; "--base"; "HEAD"; spec ] in
        Alcotest.(check int) "text mode" 1 code;
        Alcotest.(check bool)
          "notes the lock differs" true
          (contains "differs from its version at HEAD" err);
        Alcotest.(check bool)
          "a revision that does not exist" true
          (contains "no-such-rev" (lock_error_of ~args:[ "--base"; "no-such-rev" ] spec));
        Alcotest.(check bool)
          "an option is not a revision" true
          (contains "not a git revision" (lock_error_of ~args:[ "--base=--output=x" ] spec))))

(* --- The review --- *)

let test_review_marks_locked_rules () =
  in_dir (fun ~dir:_ ~spec ~lock:_ ->
      let _, md, _ = Test_util.run [ "doc"; "--as"; "review"; "--depth"; "2"; spec ] in
      Alcotest.(check bool) "no lock, no marker" false (contains "🔒" md);
      lock_ok [ spec; "T-01"; "T-10" ];
      let _, md, _ = Test_util.run [ "doc"; "--as"; "review"; "--depth"; "2"; spec ] in
      Alcotest.(check bool) "T-01 is marked" true (contains "- 🔒 **T-01**" md);
      Alcotest.(check bool) "T-10 is marked" true (contains "- 🔒 **T-10**" md);
      Alcotest.(check bool) "T-11 is not" true (contains "- **T-11**" md);
      let _, json, _ =
        Test_util.run [ "doc"; "--as"; "review"; "--format"; "json"; "--depth"; "2"; spec ]
      in
      let locked id =
        J.(
          Yojson.Safe.from_string json |> member "rules" |> to_list
          |> List.find (fun r -> member "id" r |> to_string = id)
          |> member "locked" |> to_bool)
      in
      Alcotest.(check bool) "JSON: locked" true (locked "T-01");
      Alcotest.(check bool) "JSON: not locked" false (locked "T-11"))

(* --- The MCP tool --- *)

let test_mcp_tool () =
  in_dir (fun ~dir:_ ~spec ~lock:_ ->
      lock_ok [ spec; "T-01" ];
      write spec (edit tank [ ("have level >= 0.", "have level >= -5.") ]);
      let call id args =
        Yojson.Safe.to_string
          (`Assoc
             [
               ("jsonrpc", `String "2.0");
               ("id", `Int id);
               ("method", `String "tools/call");
               ( "params",
                 `Assoc [ ("name", `String "orthos_check_locks"); ("arguments", `Assoc args) ] );
             ])
      in
      let input =
        Test_util.temp_spec
          (String.concat "\n"
             [ call 1 [ ("spec_path", `String spec); ("depth", `Int 2) ]; call 2 [] ]
          ^ "\n")
      in
      let out = Filename.temp_file "orthos_lock" ".out" in
      let code =
        Sys.command
          (Filename.quote_command Test_util.orthos ~stdin:input ~stdout:out ~stderr:"/dev/null"
             [ "mcp" ])
      in
      Alcotest.(check int) "the server ends cleanly" 0 code;
      let responses =
        String.split_on_char '\n' (read out)
        |> List.filter (( <> ) "")
        |> List.map Yojson.Safe.from_string
      in
      let result id =
        J.(List.find (fun r -> member "id" r = `Int id) responses |> member "result")
      in
      let r = result 1 in
      Alcotest.(check bool)
        "a violation is a report, not a tool error" false
        J.(r |> member "isError" |> to_bool);
      let report = J.member "structuredContent" r in
      Alcotest.(check string) "command" "lock" J.(report |> member "command" |> to_string);
      Alcotest.(check bool) "not ok" false J.(report |> member "ok" |> to_bool);
      Alcotest.(check string)
        "kind" "locked-rule-violation"
        J.(report |> member "findings" |> index 0 |> member "kind" |> to_string);
      Alcotest.(check bool)
        "the summary shows the finding" true
        (List.exists
           (contains "locked-rule-violation")
           J.(r |> member "content" |> to_list |> List.map (fun c -> member "text" c |> to_string)));
      Alcotest.(check bool) "spec_path is required" true J.(result 2 |> member "isError" |> to_bool))

let () =
  Alcotest.run "orthos locks"
    [
      ( "lock --check",
        [
          Alcotest.test_case "an unrelated edit passes" `Quick test_unrelated_edit_passes;
          Alcotest.test_case "a weakened invariant fails" `Quick test_weakened_invariant_fails;
          Alcotest.test_case "a changed transition fails" `Quick test_changed_transition_fails;
          Alcotest.test_case "a removed rule fails" `Quick test_removed_rule_fails;
          Alcotest.test_case "strengthening passes with a note" `Quick
            test_strengthened_passes_with_note;
          Alcotest.test_case "flags of the other mode" `Quick test_flags_of_the_other_mode;
          Alcotest.test_case "text output" `Quick test_text_output;
          Alcotest.test_case "JSON report" `Quick test_json_report;
          Alcotest.test_case "--base reads the lock from a revision" `Quick test_base_revision;
        ] );
      ( "lock file",
        [
          Alcotest.test_case "missing or corrupt lock files" `Quick test_lock_file_errors;
          Alcotest.test_case "orthos lock" `Quick test_lock_command;
          Alcotest.test_case "orthos lock does not bless a change" `Quick
            test_lock_does_not_bless_a_change;
        ] );
      ( "surfaces",
        [
          Alcotest.test_case "review marks locked rules" `Quick test_review_marks_locked_rules;
          Alcotest.test_case "MCP tool" `Quick test_mcp_tool;
        ] );
    ]
