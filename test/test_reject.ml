open Ears.Ast
open Ears.Finding
open Lint.Z3_check
open Test_util

let wallet_declines =
  {|
[W-04] When Deposit(amt) occurs,
       if status == Open and amt <= 0,
       the system shall reject with "deposit must be positive".
[W-05] When Deposit(amt) occurs, if status == Closed,
       the system shall ignore because "a closed wallet takes no deposits".
[W-06] When Close occurs, if status == Closed,
       the system shall ignore because "closing twice is harmless".
|}

let test_rej_parse_outcomes () =
  let spec = parse_string (wallet_with_rules wallet_declines) in
  let outcome id =
    match List.find (fun (r : rule) -> r.id = id) spec.rules with
    | { kind = EventDriven { outcome; _ }; _ } -> outcome
    | _ -> Alcotest.failf "%s is not an event rule" id
  in
  (match outcome "W-04" with
  | Reject "deposit must be positive" -> ()
  | _ -> Alcotest.fail "W-04 should reject with its reason");
  (match outcome "W-05" with
  | Ignore "a closed wallet takes no deposits" -> ()
  | _ -> Alcotest.fail "W-05 should ignore with its reason");
  match outcome "W-02" with
  | Transition { target = Goto "Open"; updates = [ ("balance", _) ]; _ } -> ()
  | _ -> Alcotest.fail "W-02 should stay in Open and set balance"

let expect_parse_error ~line ~sub src =
  match Ears.Parse.spec_of_string src with
  | Ok _ -> Alcotest.failf "expected a parse error mentioning %S" sub
  | Error e ->
      Alcotest.(check int) "error line" line e.line;
      if not (contains_substring ~sub e.message) then
        Alcotest.failf "expected %S in %S" sub e.message

let test_rej_reason_required () =
  (* The wallet template puts the extra rules from line 20 on *)
  expect_parse_error ~line:21 ~sub:"needs a reason: shall reject with"
    (wallet_with_rules
       {|
[W-04] When Deposit(amt) occurs, if amt <= 0,
       the system shall reject.|});
  expect_parse_error ~line:21 ~sub:"needs a reason: shall ignore because"
    (wallet_with_rules
       {|
[W-05] When Close occurs, if status == Closed,
       the system shall ignore.|});
  let f =
    the_type_error MissingReason
      (wallet_with_rules
         {|
[W-04] When Deposit(amt) occurs, if amt <= 0,
       the system shall reject with "  ".|})
  in
  Alcotest.(check (list string)) "rule" [ "W-04" ] f.rule_ids;
  check_message f "say why the input is rejected"

let test_rej_no_effects () =
  expect_parse_error ~line:22 ~sub:"cannot set fields or emit commands"
    (wallet_with_rules
       {|
[W-04] When Deposit(amt) occurs, if amt <= 0,
       the system shall reject with "deposit must be positive"
       and emit PersistState.|});
  expect_parse_error ~line:21 ~sub:"an ignore rule cannot set fields"
    (wallet_with_rules
       {|
[W-05] When Close occurs, if status == Closed,
       the system shall ignore because "harmless" and set balance = 0.|})

let test_rej_guard_typechecked () =
  let f =
    the_type_error UnknownName
      (wallet_with_rules
         {|
[W-04] When Deposit(amt) occurs, if amount <= 0,
       the system shall reject with "deposit must be positive".|})
  in
  Alcotest.(check (list string)) "rule" [ "W-04" ] f.rule_ids;
  check_message f "unknown name amount"

let test_rej_covers_gaps () =
  let gaps src = List.filter (fun f -> f.kind = CoverageGap) (check_spec (parse_string src)) in
  (* Without the declines: Deposit has a gap in Open (amt <= 0) *)
  Alcotest.(check int) "gap before" 1 (List.length (gaps (wallet_with_rules "")));
  expect_no_findings (check_spec (parse_string (wallet_with_rules wallet_declines)));
  (* An ignore that covers only part of the gap leaves the rest reported *)
  let partial =
    gaps
      (wallet_with_rules
         {|
[W-04] When Deposit(amt) occurs, if status == Open and amt < 0,
       the system shall ignore because "refunds arrive as negatives".|})
  in
  match partial with
  | [ f ] ->
      Alcotest.(check (list string)) "handlers" [ "W-02"; "W-04" ] (sorted_ids f);
      Alcotest.check value "witness" (Int 0) (witness_value f "amt")
  | fs -> Alcotest.failf "expected one gap, got:\n%s" (show_findings fs)

let test_rej_overlap_with_transition () =
  let fs =
    check_spec
      (parse_string
         (wallet_with_rules
            {|
[W-04] When Deposit(amt) occurs,
       if status == Open and amt < 10,
       the system shall reject with "deposits start at 10".|}))
  in
  let f = the_finding OverlappingGuards fs in
  Alcotest.(check bool) "is error" true (f.severity = Error);
  Alcotest.(check (list string)) "rules" [ "W-02"; "W-04" ] (sorted_ids f)

let test_rej_dead_rule () =
  let fs =
    check_spec
      (parse_string
         (wallet_with_rules
            {|
[W-04] When Deposit(amt) occurs,
       if status == Open and balance < 0,
       the system shall reject with "overdrawn".|}))
  in
  let f = the_finding DeadTransition fs in
  Alcotest.(check (list string)) "core" [ "W-01"; "W-04" ] (sorted_ids f)

let test_rej_doc_viz () =
  let spec = parse_string (wallet_with_rules wallet_declines) in
  let has what sub text =
    if not (contains_substring ~sub text) then
      Alcotest.failf "%s: expected %S in:\n%s" what sub text
  in
  let md = Reports.Doc.generate_markdown spec in
  has "doc reject row"
    "| `W-04` | Open | `Deposit(amt)` | `status == Open and amt <= 0` | *rejected:* deposit must \
     be positive | — | — |"
    md;
  has "doc ignore row" "*ignored:* closing twice is harmless" md;
  Alcotest.(check bool) "no diagram edge for a reject" false (contains_substring ~sub:"[W-04]" md);
  let html = Reports.Viz.generate_html spec in
  has "viz declines" {|"kind":"rejected","reason":"deposit must be positive"|} html;
  Alcotest.(check bool)
    "declines are not edges" false
    (contains_substring
       ~sub:
         {|"id":"W-04","event":"Deposit","params":"amt","guard":"status == Open and amt <= 0","from":"Open"|}
       html)

let test_rej_trace_replay () =
  let spec = parse_string (wallet_with_rules wallet_declines) in
  let trace states =
    Printf.sprintf {|{ "states": [ %s ] }|}
      (List.mapi
         (fun i (st, bal, emitted) ->
           Printf.sprintf
             {|{ "#meta": { "index": %d }, "current": { "status": { "tag": %S }, "balance": %d }, "lastEmitted": { "#set": [ %s ] } }|}
             i st bal
             (String.concat ", " (List.map (Printf.sprintf {|{ "tag": %S }|}) emitted)))
         states
      |> String.concat ", ")
  in
  (* A rejected or ignored step is a stutter: accepted *)
  (match
     Traces.Trace.verify_trace spec
       (trace [ ("Open", 5, []); ("Open", 5, []); ("Closed", 5, []); ("Closed", 5, []) ])
   with
  | Ok { transitions_checked; _ } -> Alcotest.(check int) "transitions" 3 transitions_checked
  | Error vs ->
      Alcotest.failf "unexpected violations: %s"
        (List.map Traces.Trace.string_of_violation vs |> String.concat "; "));
  (* A reject never explains a change: Closed -> Open matches only W-05/W-06 guards *)
  match
    Traces.Trace.verify_trace spec
      (trace [ ("Open", 5, []); ("Closed", 5, []); ("Open", 7, [ "PersistState" ]) ])
  with
  | Error [ Traces.Trace.IllegalTransition _ ] -> ()
  | Ok _ -> Alcotest.fail "a reject or ignore must not explain a state change"
  | Error vs ->
      Alcotest.failf "unexpected violations: %s"
        (List.map Traces.Trace.string_of_violation vs |> String.concat "; ")

let test_rej_step_outcomes () =
  let model = Model.Ir.of_spec (parse_string (wallet_with_rules wallet_declines)) in
  let has what sub code =
    if not (contains_substring ~sub code) then
      Alcotest.failf "%s: expected %S in:\n%s" what sub code
  in
  let ts = Codegen.Ts.generate model in
  has "TS result union" {|export type WalletStepResult =|} ts;
  List.iter
    (fun o -> has "TS variant" (Printf.sprintf {|readonly outcome: "%s";|} o) ts)
    [ "transitioned"; "rejected"; "ignored" ];
  has "TS unhandled variant" {|| { readonly outcome: "unhandled"; readonly state: WalletState };|}
    ts;
  has "TS step type" "): WalletStepResult {" ts;
  has "TS transitioned" "outcome: \"transitioned\",\n      rule: \"W-02\",\n      state: nextState,"
    ts;
  has "TS rejected"
    {|return { outcome: "rejected", rule: "W-04", reason: "deposit must be positive", state };|} ts;
  has "TS ignored"
    {|return { outcome: "ignored", rule: "W-06", reason: "closing twice is harmless", state };|} ts;
  has "TS unhandled fallthrough" {|return { outcome: "unhandled", state };|} ts;
  let rs = Codegen.Rust.generate model in
  has "Rust outcome enum" "pub enum WalletOutcome {" rs;
  has "Rust step type" "pub fn step(state: &WalletState, event: WalletEvent) -> WalletOutcome {" rs;
  has "Rust transitioned"
    {|return WalletOutcome::Transitioned { rule: "W-02", state: next_state, commands };|} rs;
  has "Rust rejected"
    "return WalletOutcome::Rejected {\n\
    \            rule: \"W-04\",\n\
    \            reason: \"deposit must be positive\",\n\
    \            state: state.clone(),\n\
    \        };"
    rs;
  has "Rust ignored"
    "return WalletOutcome::Ignored {\n\
    \            rule: \"W-05\",\n\
    \            reason: \"a closed wallet takes no deposits\",\n\
    \            state: state.clone(),\n\
    \        };"
    rs;
  has "Rust unhandled" "WalletOutcome::Unhandled { state: state.clone() }" rs;
  has "Rust state accessor" "pub fn state(&self) -> &WalletState {" rs;
  let ml = Codegen.Ocaml.generate model in
  has "OCaml outcome type" "| Rejected of { rule : string; reason : string; state : state }" ml;
  has "OCaml step type" "let step (state : state) (event : event) : outcome =" ml;
  has "OCaml rejected" {|Rejected { rule = "W-04"; reason = "deposit must be positive"; state }|} ml;
  has "OCaml ignored" {|Ignored { rule = "W-06"; reason = "closing twice is harmless"; state }|} ml;
  has "OCaml unhandled" "else Unhandled { state }" ml;
  has "OCaml state accessor" "let state_of_outcome = function" ml;
  let prop = Codegen.Prop_ts.generate model in
  has "prop: only transitions emit" "checkCommandBoundary(state, commandsOf(res))" prop;
  has "prop: declines keep the state"
    {|if (res.outcome !== "transitioned" && stringify(res.state) !== stringify(state)) {|} prop;
  has "prop: outcome counts" "outcomes[res.outcome]++;" prop;
  has "prop: shell reports its outcome" "dispatch(event: WalletEvent): WalletStepResult;" prop;
  has "prop: shell outcome compared" "if (stringify(actual) !== stringify(expected)) {" prop;
  let sim = Codegen.Sim_ts.generate model in
  has "sim: declines record no commands"
    {|const commands = res.outcome === "transitioned" ? res.commands : [];|} sim;
  has "sim: outcome in #meta" {|"#meta": { index, ...meta },|} sim

let () =
  Alcotest.run "orthos reject"
    [
      ( "reject+ignore",
        [
          Alcotest.test_case "parse outcomes" `Quick test_rej_parse_outcomes;
          Alcotest.test_case "reason required" `Quick test_rej_reason_required;
          Alcotest.test_case "no updates or emits" `Quick test_rej_no_effects;
          Alcotest.test_case "guard type-checked" `Quick test_rej_guard_typechecked;
          Alcotest.test_case "gaps covered" `Quick test_rej_covers_gaps;
          Alcotest.test_case "overlap with transition" `Quick test_rej_overlap_with_transition;
          Alcotest.test_case "dead reject rule" `Quick test_rej_dead_rule;
          Alcotest.test_case "doc and viz" `Quick test_rej_doc_viz;
          Alcotest.test_case "trace replay" `Quick test_rej_trace_replay;
          Alcotest.test_case "step outcomes in every target" `Quick test_rej_step_outcomes;
        ] );
    ]
