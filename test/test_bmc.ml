open Ears.Finding
open Lint.Z3_check
open Test_util

let counter_src =
  {|
domain Counter {
  entity Counter { n: Int }
  states { Open, Closed }
  initial Open where n == 0
  events { Inc, Close }
  commands { Ping(count: Int) }
}

[C-01] Every Counter shall have n <= 2.
[C-02] When Inc occurs, if status == Open,
       the system shall stay in Open and set n = n + 1 and emit Ping(n).
[C-03] When Close occurs, if status == Open,
       the system shall transition to Closed.
|}

let test_bmc_violation_trace () =
  let spec = parse_string counter_src in
  let f = the_finding InvariantViolation (check_spec spec) in
  Alcotest.(check bool) "is error" true (f.severity = Error);
  Alcotest.(check (list string)) "rule ids" [ "C-02"; "C-01" ] f.rule_ids;
  let c = the_counterexample f in
  (* The shortest path: n is 0 initially, 3 after three increments *)
  Alcotest.(check (list string))
    "steps"
    [ "Inc -> C-02"; "Inc -> C-02"; "Inc -> C-02" ]
    (outcomes c);
  Alcotest.check value "initial n" (Int 0) (List.assoc "n" c.initial);
  Alcotest.check value "final n" (Int 3) (final_value c "n");
  (* Command arguments read the pre-state, as in the generated code *)
  Alcotest.(check (list (list (pair string value))))
    "commands"
    [ [ ("count", Int 0) ]; [ ("count", Int 1) ]; [ ("count", Int 2) ] ]
    (List.map
       (fun (st : step) -> List.concat_map (fun (e : emitted) -> e.args) st.commands)
       c.steps);
  Alcotest.(check (option (list (pair string value))))
    "witness is the last pre-state"
    (Some [ ("status", State "Open"); ("n", Int 2) ])
    f.witness;
  (* JSON: the full initial state, then only what each step changed *)
  let json =
    Ears.Report.to_json ~command:"lint" ~file:"counter.orthos" ~ok:false
      [ { Ears.Report.file = "counter.orthos"; finding = f } ]
  in
  let cx = J.(json |> member "findings" |> index 0 |> member "counterexample") in
  Alcotest.(check (list string))
    "initial fields" [ "status"; "n" ]
    J.(cx |> member "initial" |> to_list |> List.map (fun v -> v |> member "name" |> to_string));
  Alcotest.(check (list string))
    "changes"
    [
      {|[{"name":"n","type":"int","value":1}]|};
      {|[{"name":"n","type":"int","value":2}]|};
      {|[{"name":"n","type":"int","value":3}]|};
    ]
    J.(
      cx |> member "steps" |> to_list
      |> List.map (fun st -> Yojson.Safe.to_string (member "changes" st)));
  (* Replay agrees: every step is legal, only the last state violates C-01 *)
  match Traces.Trace.verify_trace spec (itf_of_counterexample c) with
  | Error [ Traces.Trace.InvariantViolation { state_index = 3; rule_id = "C-01" } ] -> ()
  | Error vs ->
      Alcotest.failf "unexpected replay violations: %s"
        (String.concat "; " (List.map Traces.Trace.string_of_violation vs))
  | Ok _ -> Alcotest.fail "replay found no violation"

let test_bmc_depth_bound () =
  let spec = parse_string counter_src in
  (* Without Spacer, which would refute C-01 beyond the depth *)
  let check_spec ~depth = check_spec ~depth ~proof_timeout_ms:0 in
  let f = the_finding InvariantViolation (check_spec ~depth:2 spec) in
  Alcotest.(check bool) "downgraded" true (f.severity = Warning);
  Alcotest.(check bool) "no counterexample" true (f.counterexample = None);
  Alcotest.(check bool)
    "says why" true
    (contains_substring ~sub:"no such pre-state is reached within 2 steps" f.message);
  let f = the_finding InvariantViolation (check_spec ~depth:0 spec) in
  Alcotest.(check bool)
    "depth 0 keeps the one-step verdict" true
    (f.severity = Error && f.counterexample = None)

let even_src =
  {|
domain Even {
  entity Even { n: Int }
  states { Open }
  initial Open where n == 0
  events { Step }
  commands { }
}

[E-01] Every Even shall have n != 5.
[E-02] When Step occurs, if status == Open,
       the system shall stay in Open and set n = n + 2.
|}

let test_bmc_not_inductive_but_safe () =
  (* Without Spacer, which would prove E-01 *)
  let fs = check_spec ~proof_timeout_ms:0 (parse_string even_src) in
  expect_no_errors fs;
  let f = the_finding InvariantViolation fs in
  Alcotest.(check bool) "warning" true (f.severity = Warning);
  Alcotest.(check bool) "no counterexample" true (f.counterexample = None);
  Alcotest.(check bool) "explains" true (contains_substring ~sub:"E-01 is not inductive" f.message);
  (* The one-step witness is a pre-state no path reaches *)
  Alcotest.check value "unreachable pre-state" (Int 3) (witness_value f "n")

let test_bmc_unreachable_states () =
  let src =
    {|
domain Chain {
  entity Chain { }
  states { A, B, C, D }
  initial A
  events { Next }
  commands { }
}

[H-01] When Next occurs, if status == A, the system shall transition to B.
[H-02] When Next occurs, if status == B, the system shall transition to C.
[H-03] When Next occurs, if status == D, the system shall transition to A.
|}
  in
  let unreachable depth =
    check_spec ~depth (parse_string src)
    |> List.filter (fun f -> f.kind = UnreachableState)
    |> List.map (fun f -> List.hd (String.split_on_char ' ' f.message))
  in
  Alcotest.(check (list string)) "depth 1" [ "C"; "D" ] (unreachable 1);
  Alcotest.(check (list string)) "depth 2" [ "D" ] (unreachable 2);
  Alcotest.(check (list string)) "depth 0 does not search" [] (unreachable 0)

let test_bmc_gap_triage () =
  let src =
    {|
domain Payment {
  entity Payment { amount: Int }
  states { Pending, Authorized, Captured }
  initial Pending where amount > 0
  events { Authorize, Capture(req_amount: Int) }
  commands { }
}

[POL-01] Every Payment shall have amount > 0.
[POL-02] When Capture(req_amount) occurs,
         if status == Authorized and req_amount == amount,
         the system shall transition to Captured.
[POL-03] When Capture(req_amount) occurs,
         if status == Pending and amount > 100,
         the system shall reject with "authorize first".
|}
  in
  (* Without a way into Authorized its gap is not reachable: a note *)
  let fs = check_spec (parse_string src) in
  let gap state =
    List.find
      (fun f -> f.kind = CoverageGap && contains_substring ~sub:("Capture in " ^ state) f.message)
      fs
  in
  let f = gap "Authorized" in
  Alcotest.(check bool) "note" true (f.severity = Note);
  Alcotest.(check bool)
    "bounded" true
    (contains_substring ~sub:"only in states not reached within 8 steps" f.message);
  (* The Pending gap (amount <= 100) holds in the initial states *)
  let f = gap "Pending" in
  Alcotest.(check bool) "warning" true (f.severity = Warning);
  let c = the_counterexample f in
  Alcotest.(check (list string))
    "ends unhandled"
    [ "Capture -> unhandled: no rule matches" ]
    (outcomes c);
  (* With Authorize, the Authorized gap is reached too *)
  let reachable =
    src
    ^ {|
[POL-04] When Authorize occurs, if status == Pending,
         the system shall transition to Authorized.
|}
  in
  let fs = check_spec (parse_string reachable) in
  let f =
    List.find
      (fun f -> f.kind = CoverageGap && contains_substring ~sub:"Capture in Authorized" f.message)
      fs
  in
  Alcotest.(check bool) "now a warning" true (f.severity = Warning);
  Alcotest.(check (list string))
    "path"
    [ "Authorize -> POL-04"; "Capture -> unhandled: no rule matches" ]
    (outcomes (the_counterexample f))

let test_bmc_first_match () =
  let src =
    {|
domain Gate {
  entity Gate { limit: Int }
  states { Idle, Busy, Done }
  initial Idle where limit == 3
  events { Go(n: Int) }
  commands { }
}

[G-01] When Go(n: Int) occurs, if status == Idle and n > 0,
       the system shall transition to Busy.
[G-02] When Go(n: Int) occurs, if status == Idle and n > limit,
       the system shall transition to Done.
|}
  in
  let f = the_finding OverlappingGuards (check_spec (parse_string src)) in
  let c = the_counterexample f in
  (* Generated code takes the first rule in order *)
  Alcotest.(check (list string)) "first rule fires" [ "Go -> G-01" ] (outcomes c);
  Alcotest.check value "and moves to its target" (State "Busy") (final_value c "status");
  match (List.hd c.steps).params with
  | [ ("n", Int n) ] -> Alcotest.(check bool) "both guards hold" true (n > 3)
  | _ -> Alcotest.fail "expected the n param"

let test_bmc_forbidden_emit_path () =
  let src =
    {|
domain Door {
  entity Door { }
  states { Shut, Ajar, Open }
  initial Shut
  events { Push, Pull }
  commands { Alarm }
}

[D-01] While in Ajar, a Door shall not emit Alarm.
[D-02] When Push occurs, if status == Shut, the system shall transition to Ajar.
[D-03] When Pull occurs, if status == Ajar or status == Open,
       the system shall transition to Open and emit Alarm.
|}
  in
  let f = the_finding ForbiddenEmit (check_spec (parse_string src)) in
  Alcotest.(check bool) "error" true (f.severity = Error);
  let c = the_counterexample f in
  Alcotest.(check (list string)) "path" [ "Push -> D-02"; "Pull -> D-03" ] (outcomes c);
  Alcotest.(check (list string))
    "emits" [ "Alarm" ]
    (List.map (fun e -> e.command) (List.nth c.steps 1).commands)

let test_bmc_collections_in_path () =
  let child =
    parse_string
      {|
domain Kid {
  entity Kid { }
  states { Idle, Active }
  initial Idle
  events { }
  commands { }
}
|}
  in
  let src =
    {|
import "./kid.orthos" as Kid

domain Parent {
  entity Parent { seen: Set<String>, kids: Map<String, Kid>, last: String }
  states { Open }
  initial Open where last == ""
  events { Spawn(k: String) }
  commands { }
}

[P-01] Every Parent shall have not ("b" in kids and "a" in seen).
[P-02] When Spawn(k: String) occurs, if status == Open and k != "",
       the system shall stay in Open
       and set seen = add(seen, k), kids = set_status(kids, k, Kid::Active), last = k.
|}
  in
  let f =
    the_finding InvariantViolation
      (check_spec ~imported_specs:[ ("Kid", child) ] (parse_string src))
  in
  let c = the_counterexample f in
  Alcotest.(check int) "two spawns" 2 (List.length c.steps);
  Alcotest.check value "set" (Set [ String "a"; String "b" ]) (final_value c "seen");
  Alcotest.check value "sub-machine statuses"
    (Map [ (String "a", State "Kid::Active"); (String "b", State "Kid::Active") ])
    (final_value c "kids");
  Alcotest.check value "initial map is empty" (Map []) (List.assoc "kids" c.initial)

(* A transition is blamed for an invariant only on the step
   that first breaks it, never for a violation an earlier step caused *)
let test_bmc_blames_first_break () =
  let src =
    {|
domain Host {
  entity Host { host: Int, remote: Int, registered: Bool }
  states { Live }
  initial Live where host == 3 and remote == 0 and not registered
  terminal Live
  events { Register(v: Int), Rollback }
  commands { Deploy(version: Int) }
}

[H-01] Every Host shall have (not registered) or remote <= host.
[H-02] When Register(v: Int) occurs, if status == Live and not registered and v > 0,
       the system shall stay in Live and set registered = true, remote = v.
[H-03] When Rollback occurs, if status == Live and host > 1,
       the system shall stay in Live and set host = host - 1 and emit Deploy(host - 1).
|}
  in
  let fs = check_spec (parse_string src) in
  let holds w =
    match (List.assoc "registered" w, List.assoc "remote" w, List.assoc "host" w) with
    | Bool false, _, _ -> true
    | Bool true, Int r, Int h -> r <= h
    | _ -> Alcotest.fail "unexpected values"
  in
  List.iter
    (fun rule ->
      let f =
        List.find (fun f -> f.kind = InvariantViolation && f.rule_ids = [ rule; "H-01" ]) fs
      in
      let c = the_counterexample f in
      let states = c.initial :: List.map (fun (st : step) -> st.state) c.steps in
      let before = List.filteri (fun i _ -> i < List.length c.steps) states in
      Alcotest.(check bool)
        (rule ^ ": H-01 held before the last step")
        true (List.for_all holds before);
      Alcotest.(check bool)
        (rule ^ ": and the last step breaks it")
        false
        (holds (List.nth states (List.length c.steps)));
      match List.rev c.steps with
      | last :: _ ->
          Alcotest.(check string)
            (rule ^ ": blamed step") rule
            (string_of_step_outcome last.outcome)
      | [] -> Alcotest.fail "empty path")
    [ "H-02"; "H-03" ]

let string_of_evidence_level = function
  | Proved how -> "proved (" ^ string_of_proof_method how ^ ")"
  | Bounded k -> Printf.sprintf "bounded %d" k
  | Violated -> "violated"

let check_levels name expected r =
  let level =
    Alcotest.testable (fun ppf l -> Format.pp_print_string ppf (string_of_evidence_level l)) ( = )
  in
  Alcotest.(check (option (list (pair string level))))
    name expected
    (Option.map (List.map (fun e -> (subject_name e.subject, e.level))) r.evidence)

(* [n] counts up by 2 from 0, so it is never odd; [n != target] is not
   inductive on its own *)
let parity_src target =
  Printf.sprintf
    {|
domain P {
  entity P { n: Int }
  states { S }
  initial S where n == 0
  events { Inc }
  commands { }
}

[P-01] Every P shall have n != %d.
[P-02] When Inc occurs, if status == S,
       the system shall stay in S and set n = n + 2.
|}
    target

(* Each safety rule states the strongest evidence for
   it; an invariant that is part of an inductive set is proved, one that
   only bounded model checking cleared is reported as bounded *)
let test_evidence_levels () =
  let src =
    {|
domain C {
  entity C { n: Int }
  states { S }
  initial S where n == 0
  terminal S
  events { Inc }
  commands { Ping(count: Int) }
}

[C-01] Every C shall have n != 20.
[C-02] Every C shall have n >= 0.
[C-03] When Inc occurs, if status == S,
       the system shall stay in S and set n = n + 1 and emit Ping(n).
|}
  in
  let spec = parse_string src in
  let check = check_levels in
  let bounded_only = lint ~proof_timeout_ms:0 in
  (* the verdicts that need the solver to finish get room to, so a loaded machine cannot turn them
     into a bounded or unknown result *)
  let unhurried = lint ~bmc_budget_ms:120_000 ~proof_timeout_ms:60_000 ~proof_budget_ms:120_000 in
  check "bounded and proved"
    (Some [ ("C-01", Bounded 8); ("C-02", Proved Inductive) ])
    (bounded_only spec);
  check "the depth asked for"
    (Some [ ("C-01", Bounded 3); ("C-02", Proved Inductive) ])
    (lint ~depth:3 ~proof_timeout_ms:0 spec);
  check "violated on a path"
    (Some [ ("C-01", Violated); ("C-02", Proved Inductive) ])
    (unhurried ~depth:25 spec);
  check "counter: violated" (Some [ ("C-01", Violated) ]) (unhurried (parse_string counter_src));
  (* Spacer refutes C-01 on the path of 20 steps that bounded model
     checking to depth 8 does not reach *)
  check "violated beyond the depth"
    (Some [ ("C-01", Violated); ("C-02", Proved Inductive) ])
    (unhurried spec);
  let json r =
    Ears.Report.to_json ~command:"lint" ~file:"c.orthos" ~evidence:(Option.get r.evidence) ~ok:true
      []
    |> Yojson.Safe.Util.member "evidence"
    |> Yojson.Safe.to_string
  in
  Alcotest.(check string)
    "json"
    {|[{"rule":"C-01","level":"bounded","depth":8},{"rule":"C-02","level":"proved","method":"inductive"}]|}
    (json (bounded_only spec));
  Alcotest.(check string)
    "json, proved by Spacer" {|[{"rule":"P-01","level":"proved","method":"spacer"}]|}
    (json (lint (parse_string (parity_src 5))))

let the_note kind fs =
  match List.filter (fun f -> f.kind = kind && f.severity = Note) fs with
  | [ f ] -> f
  | found ->
      Alcotest.failf "Expected one %s note, got %d:\n%s" (string_of_kind kind) (List.length found)
        (show_findings fs)

(* The suggested invariant, between "inductive invariant: " and "; " *)
(* The invariant a suggested-invariant note carries, which its message
   also states *)
let suggested f =
  match f.suggestion with
  | Some { invariant; _ } ->
      if not (contains_substring ~sub:("inductive invariant: " ^ invariant ^ ";") f.message) then
        Alcotest.failf "the message does not state %s: %s" invariant f.message;
      invariant
  | None -> Alcotest.failf "no suggested invariant: %s" f.message

(* True but not inductive: Spacer proves it, and the suggested invariant,
   added as a rule, makes the proof local *)
let test_spacer_proves_not_inductive () =
  let src = parity_src 5 in
  let r = lint ~depth:2 (parse_string src) in
  check_levels "proved by Spacer" (Some [ ("P-01", Proved Spacer) ]) r;
  expect_no_errors r.findings;
  Alcotest.(check int)
    "the one-step finding is settled" 0
    (List.length (List.filter (fun f -> f.kind = InvariantViolation) r.findings));
  let note = the_note SuggestedInvariant r.findings in
  Alcotest.(check (list string)) "about P-01" [ "P-01" ] note.rule_ids;
  Alcotest.(check bool)
    "blames P-02" true
    (contains_substring ~sub:"P-02 can break it" note.message);
  Alcotest.(check bool)
    "actionable" true
    (contains_substring ~sub:"consider adding it as a rule" note.message);
  (* Without odd values below 5 (n is never odd): the enumeration Spacer
     finds for a small bound, in spec syntax *)
  let invariant = suggested note in
  List.iter
    (fun sub -> Alcotest.(check bool) ("mentions " ^ sub) true (contains_substring ~sub invariant))
    [ "n != 1"; "n != 3" ];
  let strengthened =
    parse_string (src ^ Printf.sprintf "[P-03] Every P shall have %s.\n" invariant)
  in
  check_levels "inductive with the suggestion"
    (Some [ ("P-01", Proved Inductive); ("P-03", Proved Inductive) ])
    (lint strengthened);
  (* No rule emits Ping: the spec's inductive invariants (none) already
     rule it out, so that proof is inductive, not Spacer's *)
  let with_forbid =
    {|
domain P {
  entity P { n: Int }
  states { S }
  initial S where n == 0
  events { Inc }
  commands { Ping }
}

[P-01] Every P shall have n != 5.
[P-02] When Inc occurs, if status == S,
       the system shall stay in S and set n = n + 2.
[P-03] While in S, a P shall not emit Ping.
|}
  in
  check_levels "inductive forbid"
    (Some [ ("P-01", Proved Spacer); ("P-03", Proved Inductive) ])
    (lint (parse_string with_forbid));
  check_levels "bounded without Spacer"
    (Some [ ("P-01", Bounded 8); ("P-03", Bounded 8) ])
    (lint ~proof_timeout_ms:0 (parse_string with_forbid));
  (* A larger bound: Spacer generalises to parity, which the spec
     language cannot state *)
  let r = lint (parse_string (parity_src 21)) in
  check_levels "parity" (Some [ ("P-01", Proved Spacer) ]) r;
  let note = the_note SuggestedInvariant r.findings in
  Alcotest.(check string) "parity" "mod(n, 2) != 1" (suggested note);
  Alcotest.(check bool)
    "not stateable" true
    (contains_substring ~sub:"cannot state it (it uses mod)" note.message)

(* A violation deeper than the bounded search *)
let test_spacer_deeper_violation () =
  let r = lint ~depth:2 (parse_string counter_src) in
  check_levels "violated" (Some [ ("C-01", Violated) ]) r;
  let f = the_finding InvariantViolation r.findings in
  Alcotest.(check bool) "error" true (f.severity = Error);
  Alcotest.(check (list string)) "rule ids" [ "C-02"; "C-01" ] f.rule_ids;
  Alcotest.(check bool) "says how" true (contains_substring ~sub:"found by Spacer" f.message);
  let c = the_counterexample f in
  Alcotest.(check int) "beyond the depth" 3 (List.length c.steps);
  Alcotest.check value "final n" (Int 3) (final_value c "n");
  (* The path is one the trace evaluator accepts up to the violation *)
  match Traces.Trace.verify_trace (parse_string counter_src) (itf_of_counterexample c) with
  | Ok _ -> Alcotest.fail "the trace breaks C-01"
  | Error violations ->
      Alcotest.(check bool)
        "only C-01" true
        (List.for_all
           (fun v -> contains_substring ~sub:"C-01" (Traces.Trace.string_of_violation v))
           violations)

(* Out of time, the rule stays bounded and a note says why *)
let test_spacer_gives_up () =
  let spec = parse_string (parity_src 101) in
  let r = lint ~proof_timeout_ms:1 spec in
  check_levels "still bounded" (Some [ ("P-01", Bounded 8) ]) r;
  expect_no_errors r.findings;
  let note = the_note Unknown r.findings in
  Alcotest.(check bool)
    "says why" true
    (contains_substring ~sub:"Spacer could not prove or refute P-01 (timed out after 1 ms)"
       note.message);
  Alcotest.(check bool)
    "the one-step finding stays" true
    (List.exists (fun f -> f.kind = InvariantViolation && f.severity = Warning) r.findings);
  let off = lint ~proof_timeout_ms:0 spec in
  check_levels "off" (Some [ ("P-01", Bounded 8) ]) off;
  Alcotest.(check int)
    "no note when off" 0
    (List.length (List.filter (fun f -> f.severity = Note) off.findings))

(* Once the budget for all rules is spent, the remaining ones stay
   bounded, each with a note, however much time a rule would get *)
let test_spacer_budget () =
  let spec = parse_string (parity_src 21) in
  let r = lint ~proof_timeout_ms:5000 ~proof_budget_ms:0 spec in
  check_levels "still bounded" (Some [ ("P-01", Bounded 8) ]) r;
  expect_no_errors r.findings;
  let note = the_note Unknown r.findings in
  Alcotest.(check bool)
    "says why" true
    (contains_substring
       ~sub:
         "Spacer did not try P-01: the proof budget of 0s for all safety rules ran out (raise it \
          with --proof-budget), so it is model-checked to depth 8 only"
       note.message);
  let r = lint ~proof_budget_ms:5000 spec in
  check_levels "proved within the budget" (Some [ ("P-01", Proved Spacer) ]) r;
  match (the_note SuggestedInvariant r.findings).suggestion with
  | Some { stateable; _ } -> Alcotest.(check bool) "mod cannot be stated" false stateable
  | None -> Alcotest.fail "no suggestion"

(* When the bounded search budget runs out, BMC stops at the deepest step it
   completed, reports that depth in the evidence, and notes why (BUG-14) *)
let test_bmc_budget () =
  let spec = parse_string (parity_src 21) in
  let r = Lint.Z3_check.lint ~depth:20 ~bmc_budget_ms:1 ~proof_timeout_ms:0 spec in
  let unknown_errors =
    List.filter (fun (f : finding) -> f.severity = Error && f.kind = Unknown) r.findings
  in
  Alcotest.(check int) "no unknown errors" 0 (List.length unknown_errors);
  let searched =
    match r.evidence with
    | Some [ { subject = Rule "P-01"; level = Bounded k } ] -> k
    | _ -> Alcotest.fail "expected Bounded evidence for P-01"
  in
  Alcotest.(check bool) "stopped before full depth" true (searched < 20);
  let note = the_note Unknown r.findings in
  Alcotest.(check bool)
    "notes stopped depth" true
    (contains_substring
       ~sub:(Printf.sprintf "bounded model checking stopped at depth %d (of 20)" searched)
       note.message);
  Alcotest.(check bool) "mentions flag" true (contains_substring ~sub:"--bmc-budget" note.message);
  let full = Lint.Z3_check.lint ~depth:8 ~bmc_budget_ms:0 ~proof_timeout_ms:0 spec in
  check_levels "full depth with budget off" (Some [ ("P-01", Bounded 8) ]) full;
  Alcotest.(check int)
    "no budget note" 0
    (List.length (List.filter (fun (f : finding) -> f.kind = Unknown) full.findings))

(* Set, Map and String fields are Z3 arrays and strings, which Spacer
   handles here *)
let test_spacer_collections () =
  let src =
    {|
domain M {
  entity M { total: Int, held: Map<Int, Int>, seen: Set<Int>, owner: String }
  states { Open }
  initial Open where total == 0
  events { Put(k: Int, v: Int), Rename(name: String) }
  commands { }
}

[M-01] Every M shall have total != -1.
[M-02] When Put(k: Int, v: Int) occurs, if status == Open and v > 0 and not (k in held),
       the system shall stay in Open and set held = put(held, k, v), seen = add(seen, k), total = total + v.
[M-03] When Put(k: Int, v: Int) occurs, if status == Open and (v <= 0 or k in held),
       the system shall reject with "bad put".
[M-04] When Rename(name: String) occurs, if status == Open,
       the system shall stay in Open and set owner = name.
|}
  in
  let r = lint ~depth:2 (parse_string src) in
  check_levels "proved" (Some [ ("M-01", Proved Spacer) ]) r;
  Alcotest.(check string)
    "suggestion" "total >= 0"
    (suggested (the_note SuggestedInvariant r.findings))

(* Enums are finite Z3 datatypes; Spacer's lemmas about them read back as
   enum values *)
let test_spacer_enums () =
  let src =
    {|
domain Light {
  enum Color { Red, Amber, Green }
  entity Light { color: Color, ticks: Map<Color, Int> }
  states { On }
  initial On where color == Color::Red and all c: Color (ticks[c] == 0)
  events { Next }
  commands { }
}

[L-01] Every Light shall have color != Color::Amber or ticks[Color::Red] >= 0.
[L-02] When Next occurs, if status == On and color == Color::Red,
       the system shall stay in On and set color = Color::Green, ticks = put(ticks, Color::Red, ticks[Color::Red] + 1).
[L-03] When Next occurs, if status == On and color == Color::Green,
       the system shall stay in On and set color = Color::Amber.
[L-04] When Next occurs, if status == On and color == Color::Amber,
       the system shall stay in On and set color = Color::Red.
|}
  in
  let r = lint ~depth:2 (parse_string src) in
  check_levels "proved" (Some [ ("L-01", Proved Spacer) ]) r;
  let note = the_note SuggestedInvariant r.findings in
  Alcotest.(check bool)
    "actionable" true
    (contains_substring ~sub:"consider adding it as a rule" note.message);
  let invariant = suggested note in
  Alcotest.(check bool) "enum values" true (contains_substring ~sub:"Color::" invariant);
  check_levels "inductive with the suggestion"
    (Some [ ("L-01", Proved Inductive); ("L-05", Proved Inductive) ])
    (lint ~depth:2
       (parse_string (src ^ Printf.sprintf "[L-05] Every Light shall have %s.\n" invariant)))

(* Alarm is forbidden in Hot, and fires there once n reaches 4 *)
let alarm_src heat_guard =
  Printf.sprintf
    {|
domain F {
  entity F { n: Int }
  states { Open, Hot }
  initial Open where n == 0
  events { Inc, Heat, Ping }
  commands { Alarm }
}

[F-01] While in Hot, an F shall not emit Alarm.
[F-02] When Inc occurs, if status == Open,
       the system shall stay in Open and set n = n + 1.
[F-03] When Heat occurs, if %s,
       the system shall transition to Hot.
[F-04] When Ping occurs, if status == Hot and n >= 4,
       the system shall stay in Hot and emit Alarm.
[F-05] When Ping occurs, if status == Hot and n < 4,
       the system shall stay in Hot.
|}
    heat_guard

let test_spacer_forbidden_emit () =
  let r = lint ~depth:2 (parse_string (alarm_src "status == Open")) in
  check_levels "violated beyond the depth" (Some [ ("F-01", Violated) ]) r;
  let f = the_finding ForbiddenEmit r.findings in
  Alcotest.(check (list string)) "rule ids" [ "F-01"; "F-04" ] f.rule_ids;
  Alcotest.(check (list string))
    "path"
    [ "Inc -> F-02"; "Inc -> F-02"; "Inc -> F-02"; "Inc -> F-02"; "Heat -> F-03"; "Ping -> F-04" ]
    (outcomes (the_counterexample f));
  (* Heating only below 2, n stays below 4 in Hot: Alarm never fires
     there, which needs an invariant the spec does not state *)
  let r = lint ~depth:2 (parse_string (alarm_src "status == Open and n < 2")) in
  check_levels "proved" (Some [ ("F-01", Proved Spacer) ]) r;
  expect_no_errors r.findings;
  Alcotest.(check int)
    "the one-step finding is settled" 0
    (List.length (List.filter (fun f -> f.kind = ForbiddenEmit) r.findings));
  let note = the_note SuggestedInvariant r.findings in
  Alcotest.(check bool)
    "what it rules out" true
    (contains_substring ~sub:"no reachable state lets a rule emit Alarm in Hot" note.message);
  (* State indices read back as the states they name *)
  let invariant = suggested note in
  Alcotest.(check string) "suggestion" "status == Open or n <= 1" invariant;
  let strengthened =
    parse_string
      (alarm_src "status == Open and n < 2"
      ^ Printf.sprintf "[F-06] Every F shall have %s.\n" invariant)
  in
  check_levels "inductive with the suggestion"
    (Some [ ("F-01", Proved Inductive); ("F-06", Proved Inductive) ])
    (lint ~depth:2 strengthened)

let lock_src terminal =
  Printf.sprintf
    {|
domain Lock {
  entity Lock { tries: Int }
  states { Open, Locked, Broken }
  initial Open where tries == 0
  %s
  events { Close, Unlock(code: Int), Smash }
  commands { }
}

[L-01] When Close occurs, if status == Open,
       the system shall transition to Locked.
[L-02] When Unlock(code: Int) occurs, if status == Locked and code == 42,
       the system shall transition to Open.
[L-03] When Unlock(code: Int) occurs, if status == Locked and code != 42 and tries < 2,
       the system shall stay in Locked and set tries = tries + 1.
[L-04] When Unlock(code: Int) occurs, if status == Locked and code != 42 and tries >= 2,
       the system shall reject with "too many tries".
[L-05] When Smash occurs, if status == Locked,
       the system shall transition to Broken.
|}
    terminal

let test_deadlocks () =
  let fs = check_spec (parse_string (lock_src "")) in
  let deadlocks = List.filter (fun f -> f.kind = Deadlock) fs in
  Alcotest.(check int) "one deadlock" 1 (List.length deadlocks);
  (* Locked always has a way out (Smash, or the right code); Broken has none *)
  let f = List.hd deadlocks in
  Alcotest.(check bool) "warning" true (f.severity = Warning);
  Alcotest.(check bool) "a sink" true (contains_substring ~sub:"Broken has no way out" f.message);
  Alcotest.(check (list string))
    "path"
    [ "Close -> L-01"; "Smash -> L-05" ]
    (outcomes (the_counterexample f));
  let fs = check_spec (parse_string (lock_src "terminal Broken")) in
  Alcotest.(check int)
    "declared terminal" 0
    (List.length (List.filter (fun f -> f.kind = Deadlock) fs));
  expect_no_errors fs

let test_stuck_state () =
  (* Locked has transitions out, but none once the tries run out *)
  let src =
    {|
domain Lock {
  entity Lock { tries: Int }
  states { Open, Locked }
  initial Open where tries == 0
  events { Close, Unlock(code: Int) }
  commands { }
}

[L-01] When Close occurs, if status == Open,
       the system shall transition to Locked.
[L-02] When Unlock(code: Int) occurs, if status == Locked and code == 42 and tries < 2,
       the system shall transition to Open.
[L-03] When Unlock(code: Int) occurs, if status == Locked and code != 42 and tries < 2,
       the system shall stay in Locked and set tries = tries + 1.
[L-04] When Unlock(code: Int) occurs, if status == Locked and tries >= 2,
       the system shall reject with "too many tries".
|}
  in
  let f = the_finding Deadlock (check_spec (parse_string src)) in
  Alcotest.(check bool) "stuck" true (contains_substring ~sub:"Locked can get stuck" f.message);
  let c = the_counterexample f in
  Alcotest.(check (list string))
    "fails twice"
    [ "Close -> L-01"; "Unlock -> L-03"; "Unlock -> L-03" ]
    (outcomes c);
  Alcotest.check value "out of tries" (Int 2) (final_value c "tries")

let test_terminal_exit () =
  let fs = check_spec (parse_string (lock_src "terminal Locked, Broken")) in
  let exits = List.filter (fun f -> f.kind = TerminalExit) fs in
  Alcotest.(check (list (list string)))
    "transitions out of Locked"
    [ [ "L-02" ]; [ "L-03" ]; [ "L-05" ] ]
    (List.map (fun f -> f.rule_ids) exits);
  List.iter
    (fun f ->
      Alcotest.(check bool) "error" true (f.severity = Error);
      Alcotest.(check (list string))
        "reached" [ "Close -> L-01" ]
        (List.filteri (fun i _ -> i = 0) (outcomes (the_counterexample f))))
    exits;
  let errs = type_errors (lock_src "terminal Lockd, Broken, Broken") in
  Alcotest.(check (list string))
    "type errors"
    [ "unknown-name"; "duplicate-declaration" ]
    (List.map (fun f -> string_of_kind f.kind) errs)

let () =
  Alcotest.run "orthos bmc"
    [
      ( "bmc",
        [
          Alcotest.test_case "violation with its shortest path" `Quick test_bmc_violation_trace;
          Alcotest.test_case "depth bound" `Quick test_bmc_depth_bound;
          Alcotest.test_case "not inductive but safe" `Quick test_bmc_not_inductive_but_safe;
          Alcotest.test_case "unreachable states" `Quick test_bmc_unreachable_states;
          Alcotest.test_case "gap triage" `Quick test_bmc_gap_triage;
          Alcotest.test_case "first matching rule fires" `Quick test_bmc_first_match;
          Alcotest.test_case "forbidden emission path" `Quick test_bmc_forbidden_emit_path;
          Alcotest.test_case "collections in a path" `Quick test_bmc_collections_in_path;
          Alcotest.test_case "blame the step that first breaks an invariant" `Quick
            test_bmc_blames_first_break;
          Alcotest.test_case "evidence per safety rule" `Quick test_evidence_levels;
          Alcotest.test_case "Spacer proves a rule that is not inductive" `Quick
            test_spacer_proves_not_inductive;
          Alcotest.test_case "Spacer refutes beyond the depth" `Quick test_spacer_deeper_violation;
          Alcotest.test_case "Spacer refutes a forbidden emission" `Quick test_spacer_forbidden_emit;
          Alcotest.test_case "Spacer gives up gracefully" `Quick test_spacer_gives_up;
          Alcotest.test_case "Spacer stays within the budget" `Quick test_spacer_budget;
          Alcotest.test_case "BMC stays within the budget (BUG-14)" `Quick test_bmc_budget;
          Alcotest.test_case "Spacer with collections and strings" `Quick test_spacer_collections;
          Alcotest.test_case "Spacer with enums" `Quick test_spacer_enums;
          Alcotest.test_case "deadlocks and terminal states" `Quick test_deadlocks;
          Alcotest.test_case "stuck state" `Quick test_stuck_state;
          Alcotest.test_case "transition out of a terminal state" `Quick test_terminal_exit;
        ] );
    ]
