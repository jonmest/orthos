(* [@critical] safety rules: the evidence floor. A critical rule that lint
   only model-checks is an error (critical-unproved) instead of a note, so a
   refactoring cannot quietly downgrade it from proved to bounded; one
   proved only assuming pure-function contracts is a warning. *)

open Ears.Ast
open Ears.Finding

let parse_string s =
  match Ears.Parse.spec_of_string s with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

let show fs = String.concat "\n" (List.map format_finding fs)
let of_kind kind fs = List.filter (fun f -> f.kind = kind) fs

let the kind fs =
  match of_kind kind fs with
  | [ f ] -> f
  | found ->
      Alcotest.failf "expected one %s finding, got %d:\n%s" (string_of_kind kind)
        (List.length found) (show fs)

let none kind fs =
  match of_kind kind fs with
  | [] -> ()
  | found -> Alcotest.failf "expected no %s finding, got:\n%s" (string_of_kind kind) (show found)

let rule spec id = List.find (fun (r : rule) -> r.id = id) spec.rules

(* CNT-01 alone is not inductive (it needs x >= 0): Spacer proves it, but
   without Spacer it is only model-checked. With [x_too], CNT-04 makes it
   inductive, so it is proved without Spacer. *)
let counter ?(mark = "@critical ") ?(x_too = false) () =
  Printf.sprintf
    {|
domain Counter {
  entity Counter { x: Int, y: Int }
  states { Running, Done }
  initial Running where x == 0 and y == 0
  terminal Done
  events { Inc, Finish }
  commands { Save }
}

[CNT-01] %sEvery Counter shall have y >= 0.
[CNT-02] When Inc occurs, if status == Running,
         the system shall stay and set x = x + 1, y = y + x.
[CNT-03] When Finish occurs, if status == Running,
         the system shall transition to Done and emit Save.
%s|}
    mark
    (if x_too then "[CNT-04] Every Counter shall have x >= 0.\n" else "")

(* No Spacer: what is not inductive stays bounded *)
let capped src = Lint.Z3_check.lint ~proof_timeout_ms:0 ~proof_budget_ms:0 (parse_string src)

(* --- Syntax --- *)

let test_parse_mark () =
  let spec = parse_string (counter ()) in
  Alcotest.(check bool) "CNT-01 is critical" true (rule spec "CNT-01").critical;
  Alcotest.(check bool) "CNT-02 is not" false (rule spec "CNT-02").critical;
  Alcotest.(check (list string)) "critical ids" [ "CNT-01" ] (Lint.Critical.critical_ids spec);
  let plain = parse_string (counter ~mark:"" ()) in
  Alcotest.(check bool) "unmarked" false (rule plain "CNT-01").critical;
  (* The mark changes nothing else about the rule *)
  Alcotest.(check bool)
    "same rule otherwise" true
    ((rule spec "CNT-01").kind = (rule plain "CNT-01").kind
    && (rule spec "CNT-01").line = (rule plain "CNT-01").line)

let test_parse_every_safety_form () =
  let src =
    {|
domain Door {
  entity Door { opens: Int }
  states { Closed, Open, Broken }
  initial Closed where opens == 0
  terminal Broken
  events { Push, Pull, Smash }
  commands { Alarm }
}

[DR-01] @critical Every Door shall have opens >= 0.
[DR-02] @critical While in Open, a Door shall have opens > 0.
[DR-03] @critical While in Closed, a Door shall not emit Alarm.
[DR-04] @critical After Broken, the system shall never emit Alarm.
[DR-05] @critical The system shall enter Open only after Push.
[DR-06] When Push occurs, if status == Closed,
        the system shall transition to Open and set opens = opens + 1.
[DR-07] When Pull occurs, if status == Open, the system shall transition to Closed.
[DR-08] When Smash occurs, if status == Open, the system shall transition to Broken.
|}
  in
  let spec = parse_string src in
  Alcotest.(check (list string))
    "every safety form"
    [ "DR-01"; "DR-02"; "DR-03"; "DR-04"; "DR-05" ]
    (Lint.Critical.critical_ids spec);
  (* All five are proved, so lint passes with the mark *)
  let r = Lint.Z3_check.lint spec in
  none CriticalUnproved r.findings;
  Alcotest.(check bool) ("no errors: " ^ show r.findings) false (has_errors r.findings)

let parse_error src =
  match Ears.Parse.spec_of_string src with
  | Ok _ -> Alcotest.fail "expected a parse error"
  | Error e -> Ears.Parse.string_of_error ~file:"<test>" e

let test_parse_errors () =
  (* An event rule has no evidence level to floor *)
  let msg =
    parse_error
      (counter ~mark:"" ()
     ^ "[CNT-09] @critical When Finish occurs, the system shall reject with \"done\".\n")
  in
  Alcotest.(check bool) msg true (Test_util.contains "only a safety rule" msg);
  Alcotest.(check bool) msg true (Test_util.contains "CNT-09" msg);
  (* Only [critical] is a rule mark *)
  let msg = parse_error (counter ~mark:"@pii " ()) in
  Alcotest.(check bool) msg true (Test_util.contains "expected critical" msg);
  (* [critical] is not a keyword: it stays usable as a name *)
  let spec =
    parse_string
      {|
domain Alert {
  entity Alert { critical: Bool }
  states { On }
  initial On where critical == false
  events { Raise }
  commands { }
}
[AL-01] @critical Every Alert shall have critical == false or critical == true.
[AL-02] When Raise occurs, the system shall stay and set critical = true.
|}
  in
  Alcotest.(check bool) "field named critical" true (rule spec "AL-01").critical

(* --- The floor --- *)

let evidence id level = { subject = Rule id; level }

let test_check_levels () =
  let spec = parse_string (counter ()) in
  let with_level level = Lint.Critical.check spec [ evidence "CNT-01" level ] in
  (* Proved, by either method: nothing (CNT-01 assumes no contract) *)
  Alcotest.(check int) "proved inductively" 0 (List.length (with_level (Proved Inductive)));
  Alcotest.(check int) "proved by Spacer" 0 (List.length (with_level (Proved Spacer)));
  (* Violated: the violation is already an error *)
  Alcotest.(check int) "violated" 0 (List.length (with_level Violated));
  (* Bounded: an error at the rule's line, naming the depth *)
  let f = the CriticalUnproved (with_level (Bounded 8)) in
  Alcotest.(check bool) "an error" true (f.severity = Error);
  Alcotest.(check (list string)) "the rule" [ "CNT-01" ] f.rule_ids;
  Alcotest.(check (option int)) "its line" (Some (rule spec "CNT-01").line) f.line;
  Alcotest.(check bool) f.message true (Test_util.contains "depth 8" f.message);
  Alcotest.(check bool) f.message true (Test_util.contains "@critical" f.message);
  let f = the CriticalUnproved (with_level (Bounded 0)) in
  Alcotest.(check bool) f.message true (Test_util.contains "one step" f.message);
  (* No evidence at all is not a proof either *)
  ignore (the CriticalUnproved (Lint.Critical.check spec []));
  (* An unmarked rule is never floored *)
  let plain = parse_string (counter ~mark:"" ()) in
  Alcotest.(check int)
    "unmarked" 0
    (List.length (Lint.Critical.check plain [ evidence "CNT-01" (Bounded 8) ]))

(* (a) A critical rule lint proves passes *)
let test_proved_passes () =
  let r = capped (counter ~x_too:true ()) in
  none CriticalUnproved r.findings;
  Alcotest.(check bool) ("no errors: " ^ show r.findings) false (has_errors r.findings);
  (* And Spacer proves the non-inductive one, given its default time *)
  let r = Lint.Z3_check.lint (parse_string (counter ())) in
  none CriticalUnproved r.findings;
  Alcotest.(check bool) ("no errors: " ^ show r.findings) false (has_errors r.findings)

(* (b) A critical rule lint only model-checks fails; unmarked, it passes *)
let test_bounded_fails () =
  let r = capped (counter ()) in
  let f = the CriticalUnproved r.findings in
  Alcotest.(check bool) "an error" true (f.severity = Error);
  Alcotest.(check (list string)) "CNT-01" [ "CNT-01" ] f.rule_ids;
  let r = capped (counter ~mark:"" ()) in
  none CriticalUnproved r.findings;
  Alcotest.(check bool) ("unmarked passes: " ^ show r.findings) false (has_errors r.findings)

(* A temporal rule's evidence is floored the same way *)
let test_temporal_bounded () =
  let src =
    {|
domain Gate {
  entity Gate { n: Int }
  states { Shut, Ajar, Sealed }
  initial Shut where n == 0
  terminal Sealed
  events { Open, Close, Seal }
  commands { Ping }
}

[GT-01] @critical After Sealed, the system shall never emit Ping.
[GT-02] When Open occurs, if status == Shut, the system shall transition to Ajar
        and set n = n + 1 and emit Ping.
[GT-03] When Close occurs, if status == Ajar, the system shall transition to Shut.
[GT-04] When Seal occurs, if status == Shut, the system shall transition to Sealed.
|}
  in
  let level r =
    List.find_map
      (fun (e : evidence) ->
        match e.subject with
        | Rule "GT-01" -> Some e.level
        | Rule _ | Obligation _ | Correlation _ -> None)
      (Option.value r.Lint.Z3_check.evidence ~default:[])
  in
  (* Without Spacer, a temporal rule is only model-checked *)
  let r = capped src in
  Alcotest.(check bool)
    "bounded" true
    (match level r with Some (Bounded _) -> true | Some (Proved _ | Violated) | None -> false);
  Alcotest.(check (list string)) "GT-01" [ "GT-01" ] (the CriticalUnproved r.findings).rule_ids;
  (* With it, the rule is proved and passes *)
  let r = Lint.Z3_check.lint (parse_string src) in
  Alcotest.(check bool)
    "proved" true
    (match level r with Some (Proved _) -> true | Some (Bounded _ | Violated) | None -> false);
  none CriticalUnproved r.findings

(* --- Host contracts --- *)

let subscription_file = "../examples/subscription/subscription.orthos"
let subscription = In_channel.with_open_bin subscription_file In_channel.input_all

let replace before after s =
  match Str.bounded_full_split (Str.regexp_string before) s 2 with
  | [ Str.Text a; Str.Delim _; Str.Text b ] -> a ^ after ^ b
  | _ -> Alcotest.failf "no %S" before

let test_assumes_contract () =
  (* SUB-01 is proved only assuming refund's contract *)
  let src = replace "[SUB-01] " "[SUB-01] @critical " subscription in
  let r = Lint.Z3_check.lint (parse_string src) in
  none CriticalUnproved r.findings;
  let f = the CriticalAssumesContract r.findings in
  Alcotest.(check bool) "a warning" true (f.severity = Warning);
  Alcotest.(check (list string)) "SUB-01" [ "SUB-01" ] f.rule_ids;
  Alcotest.(check bool) f.message true (Test_util.contains "refund's contract" f.message);
  (* SUB-02 assumes nothing: critical, proved, silent *)
  let src = replace "[SUB-02] " "[SUB-02] @critical " subscription in
  let r = Lint.Z3_check.lint (parse_string src) in
  none CriticalAssumesContract r.findings;
  none CriticalUnproved r.findings

(* --- The command line --- *)

let capped_args = [ "lint"; "--proof-budget"; "0"; "--proof-timeout"; "0" ]

let test_cli_exit () =
  let run src extra = Test_util.run (capped_args @ extra @ [ Test_util.temp_spec src ]) in
  (* (b) bounded critical: exit 1, an error saying why *)
  let code, _, err = run (counter ()) [] in
  Alcotest.(check int) ("bounded critical fails: " ^ err) 1 code;
  Alcotest.(check bool) err true (Test_util.contains "error[critical-unproved] CNT-01" err);
  (* --require-proof does not report it twice *)
  let code, _, err = run (counter ()) [ "--require-proof" ] in
  Alcotest.(check int) "still 1" 1 code;
  Alcotest.(check bool) ("one error: " ^ err) true (Test_util.contains ": 1 error" err);
  (* Unmarked, the same rule passes *)
  let code, _, err = run (counter ~mark:"" ()) [] in
  Alcotest.(check int) ("unmarked passes: " ^ err) 0 code;
  (* (a) proved critical: exit 0 *)
  let code, _, err = run (counter ~x_too:true ()) [] in
  Alcotest.(check int) ("proved critical passes: " ^ err) 0 code;
  (* JSON names the kind *)
  let code, out, _ = run (counter ()) [ "--format"; "json" ] in
  Alcotest.(check int) "json exit" 1 code;
  Alcotest.(check bool) out true (Test_util.contains "\"critical-unproved\"" out)

let test_kinds () =
  List.iter
    (fun (name, kind) ->
      Alcotest.(check bool) name true (kind_of_string name = Some kind);
      Alcotest.(check bool) name true (List.mem kind all_kinds);
      Alcotest.(check bool) name true (Test_util.contains "@critical" (explanation kind).meaning))
    [
      ("critical-unproved", CriticalUnproved); ("critical-assumes-contract", CriticalAssumesContract);
    ]

(* --- Review and the assurance report --- *)

let test_review () =
  let src = counter () in
  let spec = parse_string src in
  let r = Lint.Z3_check.lint spec in
  let t =
    Reports.Review.build ~depth:Smt.Bmc.default_depth ~source:src ~findings:r.findings
      ~evidence:r.evidence spec
  in
  let md = Reports.Review.to_markdown t in
  Alcotest.(check bool) md true (Test_util.contains "**CNT-01** *@critical* `Every Counter" md);
  Alcotest.(check bool) md true (Test_util.contains "1 @critical rule proved" md);
  let json = Reports.Review.to_json ~file:"c.orthos" t in
  let rules = Yojson.Safe.Util.(json |> member "rules" |> to_list) in
  let critical id =
    List.find_map
      (fun r ->
        if Yojson.Safe.Util.(r |> member "id" |> to_string) = id then
          Some Yojson.Safe.Util.(r |> member "critical" |> to_bool)
        else None)
      rules
  in
  Alcotest.(check (option bool)) "CNT-01 critical" (Some true) (critical "CNT-01");
  Alcotest.(check (option bool)) "CNT-02 not" (Some false) (critical "CNT-02");
  (* Unproved, the summary says so *)
  let r = capped src in
  let t =
    Reports.Review.build ~depth:Smt.Bmc.default_depth ~source:src ~findings:r.findings
      ~evidence:r.evidence spec
  in
  let md = Reports.Review.to_markdown t in
  Alcotest.(check bool) md true (Test_util.contains "1 of 1 @critical rule not proved" md)

let test_report () =
  let spec = parse_string (counter ()) in
  let r = Lint.Z3_check.lint spec in
  let t =
    Reports.Assur_report.build ~validate_targets:[] ~depth:Smt.Bmc.default_depth
      ~findings:r.findings ~evidence:r.evidence spec
  in
  let cnt01 =
    List.find (fun (ra : Reports.Assur_report.rule_assurance) -> ra.rule_id = "CNT-01") t.rules
  in
  Alcotest.(check bool) "critical" true cnt01.critical;
  let md = Reports.Assur_report.to_markdown t in
  Alcotest.(check bool) md true (Test_util.contains "`CNT-01` (@critical)" md)

let () =
  Alcotest.run "orthos critical"
    [
      ( "syntax",
        [
          Alcotest.test_case "the mark" `Quick test_parse_mark;
          Alcotest.test_case "every safety form" `Quick test_parse_every_safety_form;
          Alcotest.test_case "errors" `Quick test_parse_errors;
        ] );
      ( "floor",
        [
          Alcotest.test_case "per evidence level" `Quick test_check_levels;
          Alcotest.test_case "proved passes" `Quick test_proved_passes;
          Alcotest.test_case "bounded fails" `Quick test_bounded_fails;
          Alcotest.test_case "temporal" `Quick test_temporal_bounded;
          Alcotest.test_case "assumed contracts" `Quick test_assumes_contract;
        ] );
      ( "cli",
        [
          Alcotest.test_case "exit codes" `Quick test_cli_exit;
          Alcotest.test_case "kinds" `Quick test_kinds;
        ] );
      ( "documents",
        [
          Alcotest.test_case "review" `Quick test_review;
          Alcotest.test_case "assurance report" `Quick test_report;
        ] );
    ]
