let parse_string s =
  match Ears.Parse.spec_of_string s with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

let test_mutate_kills_invariant_and_scenario_mutants () =
  let src =
    {|
domain Pay {
  entity Pay { amount: Int, refunded: Int }
  states { Pending, Captured, Refunded }
  initial Pending where amount > 0 and refunded == 0
  terminal Refunded
  events { Capture, Refund(req: Int) }
  commands { PersistState persists, Transfer(amount: Int) irreversible }
}

[P-01] Every Pay shall have refunded >= 0 and refunded <= amount.
[P-02] When Capture occurs, if status == Pending,
       the system shall transition to Captured and emit PersistState.
[P-03] When Refund(req) occurs, if status == Captured and req == amount,
       the system shall transition to Refunded and set refunded = amount
       and emit PersistState, Transfer(req).
[P-04] When Refund(req) occurs, if status == Captured and req != amount,
       the system shall reject with "exact amount only".
|}
  in
  let spec = parse_string src in
  let rep = Lint.Mutate.run ~depth:4 spec in
  Alcotest.(check bool) "generated mutants" true (rep.total >= 4);
  Alcotest.(check bool) "killed >= 1 mutant by lint" true (rep.killed >= 1);
  (* Adding a scenario that asserts Transfer is emitted kills the drop-Transfer mutant *)
  let scs =
    match
      Traces.Scenario.parse_string
        {|
scenario "refund emits Transfer":
  given { status = Captured, amount = 100, refunded = 0 }
  when Refund(req = 100)
  then outcome == transitioned and status == Refunded and emits PersistState, Transfer
|}
    with
    | Ok xs -> xs
    | Error msg -> Alcotest.fail msg
  in
  let extra_kill m_spec =
    List.find_map
      (fun (rr : Traces.Scenario.run_result) ->
        match rr.outcome with Pass -> None | Fail _ -> Some ("scenario: " ^ rr.scenario.name))
      (Traces.Scenario.run_all m_spec scs)
  in
  let rep_with_sc = Lint.Mutate.run ~depth:4 ~extra_kill spec in
  Alcotest.(check bool)
    "scenarios kill more or equal mutants" true
    (rep_with_sc.killed >= rep.killed)

let pay_src =
  {|
domain Pay {
  entity Pay { amount: Int, refunded: Int }
  states { Pending, Captured, Refunded }
  initial Pending where amount > 0 and refunded == 0
  terminal Refunded
  events { Capture, Refund(req: Int) }
  commands { PersistState persists, Transfer(amount: Int) irreversible }
}

[P-01] Every Pay shall have refunded >= 0 and refunded <= amount.
[P-02] When Capture occurs, if status == Pending,
       the system shall transition to Captured and emit PersistState.
[P-03] When Refund(req) occurs, if status == Captured and req == amount,
       the system shall transition to Refunded and set refunded = amount
       and emit PersistState, Transfer(req).
[P-04] When Refund(req) occurs, if status == Captured and req != amount,
       the system shall reject with "exact amount only".
|}

let mutant_where spec ~rule description =
  match
    List.find_opt
      (fun (m : Lint.Mutate.mutant) -> m.rule_id = rule && m.description = description)
      (Lint.Mutate.generate spec)
  with
  | Some m -> m
  | None -> Alcotest.failf "no mutant %s" description

(* Dropping Transfer from P-03 shows on the path Capture, Refund: the
   spec's last step emits it, the mutant's does not *)
let test_first_difference () =
  let spec = parse_string pay_src in
  let m = mutant_where spec ~rule:"P-03" "drop emitted command `Transfer`" in
  match Lint.Distinguish.first_difference ~depth:4 spec ~other:m.spec with
  | Differs { path; other } ->
      Alcotest.(check (list string))
        "the path" [ "Capture"; "Refund" ]
        (List.map (fun (s : Ears.Finding.step) -> s.event) path.steps);
      let last = List.nth path.steps 1 in
      let names = List.map (fun (c : Ears.Finding.emitted) -> c.command) in
      Alcotest.(check (list string))
        "the spec emits" [ "PersistState"; "Transfer" ] (names last.commands);
      Alcotest.(check (list string)) "the mutant emits" [ "PersistState" ] (names other.commands)
  | Same_within n -> Alcotest.failf "no difference within %d steps" n
  | Same -> Alcotest.fail "proved the same"
  | Gave_up why -> Alcotest.failf "gave up: %s" why

(* A conjunct the status pins already implies changes nothing: P-02's
   guard after another conjunct is dropped, and a rule that fires only
   where an earlier one cannot *)
let test_equivalent_mutant () =
  let spec =
    parse_string
      {|
domain Gate {
  entity Gate { opened: Bool }
  states { Closed, Open }
  initial Closed where not opened
  events { Push }
  commands { Log }
}

[G-01] While in Closed, a Gate shall have not opened.
[G-02] When Push occurs, if status == Closed and not opened,
       the system shall transition to Open and set opened = true and emit Log.
|}
  in
  let m = mutant_where spec ~rule:"G-02" "drop guard conjunct `not opened`" in
  (* G-01 is inductive, and with it the dropped conjunct always holds *)
  (match Lint.Distinguish.first_difference ~depth:4 spec ~other:m.spec with
  | Same -> ()
  | Same_within n -> Alcotest.failf "only bounded, to %d steps" n
  | Differs _ -> Alcotest.fail "an equivalent mutant has no distinguishing path"
  | Gave_up why -> Alcotest.failf "gave up: %s" why);
  (match Lint.Distinguish.first_difference ~proof_timeout_ms:0 ~depth:4 spec ~other:m.spec with
  | Same_within n -> Alcotest.(check int) "without proofs, the depth searched" 4 n
  | Same | Differs _ | Gave_up _ -> Alcotest.fail "without proofs, bounded");
  let rep = Lint.Mutate.run ~depth:4 spec in
  Alcotest.(check bool)
    "reported as proved equivalent" true
    (List.exists
       (fun (e : Lint.Mutate.result_entry) ->
         match e.status with
         | Equivalent { proved; _ } -> proved
         | Killed _ | Survived _ | Unsettled _ -> false)
       rep.entries);
  Alcotest.(check int)
    "the kill rate leaves equivalent mutants out" (rep.total - rep.equivalent)
    (rep.killed + rep.survived)

(* The scenario that pins a survivor's step passes on the spec and kills
   the mutant *)
let test_pinning_scenario_kills_survivor () =
  let spec = parse_string pay_src in
  let rep = Lint.Mutate.run ~depth:4 spec in
  let survivors =
    List.filter_map
      (fun (e : Lint.Mutate.result_entry) ->
        match e.status with
        | Survived { path; _ } -> Some (e.rule_id, e.description, path)
        | Killed _ | Equivalent _ | Unsettled _ -> None)
      rep.entries
  in
  Alcotest.(check bool) "some mutant survives lint" true (survivors <> []);
  List.iter
    (fun (rule, description, path) ->
      match Traces.Scenario.pinning ~name:description path with
      | None -> Alcotest.fail "a survivor's path has a step"
      | Some sc -> (
          let passes spec =
            match (Traces.Scenario.run_one spec sc).outcome with Pass -> true | Fail _ -> false
          in
          Alcotest.(check bool) ("passes on the spec: " ^ description) true (passes spec);
          let m = mutant_where spec ~rule description in
          Alcotest.(check bool) ("fails on the mutant: " ^ description) false (passes m.spec);
          (* and it survives printing and parsing, as --capture writes it *)
          match Traces.Scenario.parse_string (Traces.Scenario.to_string sc) with
          | Ok [ _ ] -> ()
          | Ok _ | Error _ -> Alcotest.fail "the pinning scenario round-trips"))
    survivors

let test_operators () =
  let spec = parse_string pay_src in
  let mutants = Lint.Mutate.generate ~max_mutants:1000 spec in
  let has rule description =
    Alcotest.(check bool)
      (rule ^ ": " ^ description)
      true
      (List.exists
         (fun (m : Lint.Mutate.mutant) -> m.rule_id = rule && m.description = description)
         mutants)
  in
  has "P-02" "go to Refunded instead of Captured";
  has "P-02" "go to the same state (stay) instead of Captured";
  has "P-03" "set `refunded` one more";
  has "P-04" "ignore instead of reject";
  has "P-03" "drop the rule";
  has "P-04" "try it before P-03";
  (* P-02 is the only rule for Capture: dropping it would change the
     events the spec handles *)
  Alcotest.(check bool)
    "a rule alone for its event is not dropped" false
    (List.exists
       (fun (m : Lint.Mutate.mutant) -> m.rule_id = "P-02" && m.description = "drop the rule")
       mutants);
  List.iter
    (fun (m : Lint.Mutate.mutant) ->
      Alcotest.(check int)
        ("type-correct: " ^ m.description)
        0
        (List.length (Ears.Finding.errors (Ears.Typecheck.check m.spec))))
    mutants;
  let few = Lint.Mutate.generate ~max_mutants:6 spec in
  Alcotest.(check int) "at most the maximum" 6 (List.length few);
  Alcotest.(check bool)
    "spread over the rules" true
    (List.length (List.sort_uniq compare (List.map (fun (m : Lint.Mutate.mutant) -> m.rule_id) few))
    >= 3)

(* Dropping the first rule for an event can move the event after another
   one in the order the rules first handle them; the mutant still steps
   with the spec's events *)
let test_dropped_rule_keeps_events () =
  let spec =
    parse_string
      {|
domain Lamp {
  entity Lamp { n: Int }
  states { Off, On }
  initial Off where n == 0
  events { Toggle, Reset }
  commands { Log }
}

[L-01] When Toggle occurs, if status == Off,
       the system shall transition to On and emit Log.
[L-02] When Reset occurs, if status == On,
       the system shall transition to Off.
[L-03] When Toggle occurs, if status == On,
       the system shall transition to Off.
|}
  in
  let m = mutant_where spec ~rule:"L-01" "drop the rule" in
  match Lint.Distinguish.first_difference ~depth:3 spec ~other:m.spec with
  | Differs { path; other } ->
      Alcotest.(check (list string))
        "Toggle from Off" [ "Toggle" ]
        (List.map (fun (s : Ears.Finding.step) -> s.event) path.steps);
      Alcotest.(check bool) "unhandled without L-01" true (other.outcome = Ears.Finding.Unhandled)
  | Same_within _ | Same | Gave_up _ -> Alcotest.fail "dropping L-01 shows on the first Toggle"

let test_cli_mutate_capture () =
  let file = Filename.temp_file "orthos" ".scenarios" in
  Sys.remove file;
  let run extra =
    Sys.command
      (Printf.sprintf
         "../bin/main.exe harden --only mutants --max-mutants 20 --scenarios %s %s \
          ../examples/escrow/escrow.orthos >/dev/null 2>&1"
         file extra)
  in
  Alcotest.(check int) "--capture writes the scenarios" 0 (run "--capture");
  Alcotest.(check int) "with them no mutant survives" 0 (run "--strict");
  Sys.remove file

let dispute_src =
  {|
domain Case {
  entity Case { open_flag: Bool }
  states { Filed, Disputed, Closed }
  initial Filed where not open_flag
  terminal Closed
  events { Dispute, Settle }
  commands { PersistState persists }
}

[C-01] When Dispute occurs, if status == Filed,
       the system shall transition to Disputed and set open_flag = true and emit PersistState.
[C-02] When Settle occurs, if status == Disputed,
       the system shall transition to Closed and set open_flag = false and emit PersistState.
|}

(* Retargeting C-01 to Filed or Closed leaves the flag set where the spec never has it: the
   worklist suggests the unstated "not open_flag" guarantee for that state, and it kills them. *)
let test_harden_worklist () =
  let spec = parse_string dispute_src in
  let h = Reports.Harden.analyse ~depth:4 ~max_mutants:40 spec in
  Alcotest.(check bool) "suggests rules" true (h.rules <> []);
  List.iter
    (fun (r : Reports.Harden.rule) ->
      Alcotest.(check bool) (r.id ^ " kills a survivor") true (r.kills <> []))
    h.rules;
  let killer =
    List.exists
      (fun (r : Reports.Harden.rule) ->
        List.exists
          (fun (e : Lint.Mutate.result_entry) ->
            e.rule_id = "C-01" && e.description = "go to Closed instead of Disputed")
          r.kills)
      h.rules
  in
  Alcotest.(check bool) "a rule kills C-01 going to Closed" true killer;
  let killed, _ = Reports.Harden.score_after h in
  Alcotest.(check bool) "the score rises" true (killed > h.mutation.killed);
  List.iter
    (fun (e : Lint.Mutate.result_entry) ->
      List.iter
        (fun (r : Reports.Harden.rule) ->
          Alcotest.(check bool) "left survivors are killed by no rule" false (List.memq e r.kills))
        h.rules)
    h.left

let test_cli_harden () =
  let out = Filename.temp_file "orthos" ".json" in
  let code =
    Sys.command
      (Printf.sprintf
         "../bin/main.exe harden --format json ../examples/escrow/escrow.orthos >%s 2>/dev/null" out)
  in
  Alcotest.(check int) "orthos harden --format json exits 0" 0 code;
  let json = Yojson.Safe.from_file out in
  Sys.remove out;
  let open Yojson.Safe.Util in
  let rules = json |> member "rules" |> to_list in
  Alcotest.(check bool) "suggests rules" true (rules <> []);
  Alcotest.(check bool)
    "they raise the score" true
    (to_int (member "killed_with_rules" json) > to_int (member "mutation_killed" json))

(* A part's flag is refused outside it, never ignored *)
let test_cli_harden_flags_of_another_part () =
  let escrow = "../examples/escrow/escrow.orthos" in
  List.iter
    (fun (args, flag) ->
      let code, _, err = Test_util.run (("harden" :: args) @ [ escrow ]) in
      Alcotest.(check bool) (flag ^ " is refused") true (code <> 0 && Test_util.contains flag err))
    [
      ([ "--strict" ], "--strict");
      ([ "--accept"; "twice:Fund" ], "--accept");
      ([ "--apply-safe" ], "--apply-safe");
      ([ "--only"; "questions"; "--max-mutants"; "5" ], "--max-mutants");
      ([ "--only"; "mutants"; "--all" ], "--all");
      ([ "--only"; "simplify"; "--depth"; "3" ], "--depth");
    ]

let () =
  Alcotest.run "orthos mutation testing (BEH-07)"
    [
      ( "mutate",
        [
          Alcotest.test_case "kills mutants with lint and scenarios" `Quick
            test_mutate_kills_invariant_and_scenario_mutants;
          Alcotest.test_case "first difference of a mutant" `Quick test_first_difference;
          Alcotest.test_case "equivalent mutant" `Quick test_equivalent_mutant;
          Alcotest.test_case "pinning scenario kills a survivor" `Quick
            test_pinning_scenario_kills_survivor;
          Alcotest.test_case "mutation operators" `Quick test_operators;
          Alcotest.test_case "a dropped rule keeps the events" `Quick test_dropped_rule_keeps_events;
          Alcotest.test_case "CLI orthos harden --only mutants --capture" `Quick
            test_cli_mutate_capture;
          Alcotest.test_case "harden worklist (FIND-06)" `Quick test_harden_worklist;
          Alcotest.test_case "CLI orthos harden (ADV-01)" `Quick test_cli_harden;
          Alcotest.test_case "CLI harden: flags of another part" `Quick
            test_cli_harden_flags_of_another_part;
        ] );
    ]
