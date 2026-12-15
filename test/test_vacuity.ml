(* Vacuity: transitions no reachable state takes, invariants that hold only
   because their antecedent is unreachable or because the types imply them,
   temporal rules whose trigger never occurs, and rules another rule
   subsumes with the same outcome *)

open Ears.Finding
open Test_util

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

let findings src = Lint.Z3_check.check_spec (parse_string src)
let ids = Alcotest.(list string)

(* A door that is opened only while unlocked, and locked only while never
   opened: [locked and opened > 0] is never reached, though no invariant
   says so *)
let door rules =
  Printf.sprintf
    {|domain Door {
  entity Door { opened: Int, locked: Bool }
  states { Closed, Open, Broken }
  initial Closed where opened == 0 and not locked
  events { Push, Pull, Lock, Kick }
  commands { Alarm, Log }
}

[D-01] Every Door shall have opened >= 0.
[D-10] When Push occurs, if status == Closed and not locked,
       the system shall transition to Open and set opened = opened + 1 and emit Log.
[D-12] When Pull occurs, if status == Open,
       the system shall transition to Closed.
[D-14] When Push occurs, if status != Closed,
       the system shall ignore because "already open".
[D-15] When Pull occurs, if status != Open,
       the system shall ignore because "not open".
[D-16] When Lock occurs, if status == Closed and opened == 0,
       the system shall stay and set locked = true.
[D-17] When Lock occurs, if status != Closed or opened != 0,
       the system shall reject with "cannot lock".
[D-20] When Push occurs, if status == Closed and locked and opened == 0,
       the system shall reject with "locked".
%s|}
    rules

let broken_by_push =
  {|[D-11] When Push occurs, if status == Closed and locked and opened > 0,
       the system shall transition to Broken and emit Alarm.
|}

let test_vacuous_rule () =
  let fs = findings (door broken_by_push) in
  let f = the VacuousRule fs in
  Alcotest.check ids "the rule" [ "D-11" ] f.rule_ids;
  Alcotest.(check bool) "a warning" true (f.severity = Warning);
  Alcotest.(check (option int)) "its line" (Some 24) f.line;
  Alcotest.(check bool)
    "proved, with the invariant that rules it out" true
    (contains "proved by Spacer: the inductive invariant `not locked or opened <= 0` rules it out"
       f.message);
  (* Broken is reached only through D-11: reported once, as unreachable *)
  ignore (the UnreachableState fs);
  (* A reject for the same impossible input is a deliberate safety net *)
  let fs =
    findings
      (door
         {|[D-11] When Push occurs, if status == Closed and locked and opened > 0,
       the system shall reject with "a locked door that was opened is broken".
|})
  in
  none VacuousRule fs;
  (* Reachable: opened once, then locked is impossible, but the guard
     without [locked] holds *)
  none VacuousRule
    (findings
       (door
          {|[D-11] When Kick occurs, if status == Closed and opened > 0,
       the system shall transition to Broken and emit Alarm.
[D-19] When Kick occurs, if status != Closed or opened <= 0,
       the system shall ignore because "nothing happens".
|}))

let test_rules_in_unreachable_states () =
  (* D-18 can fire only in Broken, which nothing reaches: the
     unreachable state is the finding, not the rule *)
  let fs =
    findings
      (door
         (broken_by_push
        ^ {|[D-18] When Kick occurs, if status == Broken,
       the system shall stay and emit Alarm.
[D-19] When Kick occurs, if status != Broken,
       the system shall ignore because "nothing happens".
[D-04] After Kick, the system shall never emit Log.
|}
         ))
  in
  Alcotest.check (Alcotest.list ids) "only D-11" [ [ "D-11" ] ]
    (List.map (fun f -> f.rule_ids) (of_kind VacuousRule fs));
  none VacuousTemporal fs

let test_vacuous_invariant () =
  let fs = findings (door "[D-02] Every Door shall have not locked or opened == 0.\n") in
  (* locked holds after Lock: the antecedent is reachable *)
  none VacuousInvariant fs;
  let fs =
    findings (door "[D-02] Every Door shall have not (locked and opened > 0) or opened > 100.\n")
  in
  let f = the VacuousInvariant fs in
  Alcotest.check ids "the invariant" [ "D-02" ] f.rule_ids;
  Alcotest.(check bool)
    "names the antecedent and the consequent" true
    (contains "its antecedent `locked and opened > 0` holds in no reachable state" f.message
    && contains "so `opened > 100` is never required" f.message);
  Alcotest.(check bool)
    "says what to state instead" true
    (contains "state that instead: `not (locked and opened > 0)`" f.message);
  (* A state invariant written as an implication *)
  let fs =
    findings (door "[D-03] While in Open, Door shall have locked == false or opened > 100.\n")
  in
  let f = the VacuousInvariant fs in
  Alcotest.(check bool)
    "in its state" true
    (contains "its antecedent `locked != false` holds in no reachable state in Open" f.message);
  (* The types alone *)
  let fs = findings (door "[D-05] Every Door shall have locked or not locked.\n") in
  let f = the VacuousInvariant fs in
  Alcotest.(check bool)
    "a tautology" true
    (contains "the field types and configuration bounds alone imply it" f.message);
  none RedundantInvariant fs;
  (* Implied by another invariant: redundant, named *)
  let fs = findings (door "[D-06] Every Door shall have opened >= 0 or locked.\n") in
  Alcotest.check ids "redundant, not vacuous" [ "D-06"; "D-01" ]
    (the RedundantInvariant fs).rule_ids;
  none VacuousInvariant fs

let test_vacuous_temporal () =
  let fs =
    findings
      (door (broken_by_push ^ "[D-07] After Alarm is emitted, the system shall never emit Log.\n"))
  in
  let f = the VacuousTemporal fs in
  Alcotest.check ids "the rule" [ "D-07" ] f.rule_ids;
  Alcotest.(check bool)
    "names the trigger" true
    (contains "no reachable step emits Alarm" f.message);
  (* A precedence whose Q never happens constrains nothing *)
  let fs =
    findings (door (broken_by_push ^ "[D-08] The system shall emit Alarm only after Lock.\n"))
  in
  Alcotest.(check bool)
    "precedence" true
    (contains "constrains nothing" (the VacuousTemporal fs).message);
  (* Triggers that happen *)
  let fs =
    findings
      (door
         {|[D-07] After Log is emitted, the system shall never enter Broken.
[D-08] The system shall enter Open only after Push.
[D-09] After Closed, the system shall never enter Broken.
|})
  in
  none VacuousTemporal fs

let test_redundant_rule () =
  let pull_again outcome =
    door
      (Printf.sprintf
         "[D-13] When Pull occurs, if status == Open and opened > 0,\n       the system shall %s.\n"
         outcome)
  in
  let fs = findings (pull_again "transition to Closed") in
  let f = the RedundantRule fs in
  Alcotest.check ids "the redundant rule first" [ "D-13"; "D-12" ] f.rule_ids;
  Alcotest.(check bool) "a warning" true (f.severity = Warning);
  Alcotest.(check bool) "with a witness" true (Option.is_some f.witness);
  none OverlappingGuards fs;
  (* Another outcome: a real overlap *)
  let fs = findings (pull_again "transition to Closed and emit Log") in
  none RedundantRule fs;
  ignore (the OverlappingGuards fs);
  (* The same outcome written differently is the same outcome *)
  let fs =
    findings
      (door
         {|[D-13] When Push occurs, if status == Closed and not locked and opened == 0,
       the system shall transition to Open and set opened = 1 and emit Log.
|})
  in
  Alcotest.check ids "computed alike" [ "D-13"; "D-10" ] (the RedundantRule fs).rule_ids

let test_examples_have_no_vacuity () =
  List.iter
    (fun path ->
      let spec =
        match Ears.Parse.spec_of_file path with
        | Ok spec -> spec
        | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:path e)
      in
      if spec.imports = [] then
        let fs = Lint.Z3_check.check_spec spec in
        List.iter
          (fun kind -> none kind fs)
          [ VacuousRule; VacuousInvariant; VacuousTemporal; RedundantRule ])
    [ "../examples/escrow/escrow.orthos"; "../examples/onboarding/onboarding.orthos" ]

let () =
  Alcotest.run "orthos vacuity"
    [
      ( "vacuity",
        [
          Alcotest.test_case "vacuous rule" `Quick test_vacuous_rule;
          Alcotest.test_case "rules in unreachable states" `Quick test_rules_in_unreachable_states;
          Alcotest.test_case "vacuous invariant" `Quick test_vacuous_invariant;
          Alcotest.test_case "vacuous temporal rule" `Quick test_vacuous_temporal;
          Alcotest.test_case "redundant rule" `Quick test_redundant_rule;
          Alcotest.test_case "examples" `Quick test_examples_have_no_vacuity;
        ] );
    ]
