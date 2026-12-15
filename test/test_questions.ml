(* Questions about a spec and its unstated guarantees: each family is
   asked and answered, what the spec decides is not asked, the surprising
   answers rank first, a suggested rule lints and is broken by the path
   shown, recorded answers hide a question until its answer changes *)

open Test_util
module Q = Lint.Questions
module G = Lint.Guarantees
module R = Reports.Questions_report

let parse_string s =
  match Ears.Parse.spec_of_string s with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

(* A ticket that is paid, cancelled, retried and closed. Cancelled is not
   terminal, so a cancelled ticket can be paid again (and charged twice) *)
let ticket_source =
  {|domain Ticket {
  entity Ticket { tries: Int, paid: Bool, credit: Int }
  states { Open, Paid, Cancelled, Closed }
  initial Open where tries == 0 and not paid and credit == 0
  terminal Closed
  events { Pay, Cancel, Retry, Close, Spend }
  commands { Charge irreversible, Notify, Archive }
}

[T-01] Every Ticket shall have tries >= 0.
[T-02] When Pay occurs, if status == Open,
       the system shall transition to Paid and set paid = true and emit Charge.
[T-03] When Cancel occurs, if status == Paid,
       the system shall transition to Cancelled and emit Notify.
[T-04] When Retry occurs, if status == Cancelled,
       the system shall transition to Open and set tries = tries + 1.
[T-05] When Close occurs, if status == Cancelled,
       the system shall transition to Closed and emit Archive.
[T-06] While in Closed, a Ticket shall not emit Charge.
[T-07] When Spend occurs, if status == Paid and credit > 0,
       the system shall stay and set credit = credit - 1.
|}

let ticket = lazy (parse_string ticket_source)
let asked = lazy (Q.ask (Lazy.force ticket))

let question key =
  match List.find_opt (fun (q : Q.question) -> q.key = key) (Lazy.force asked).questions with
  | Some q -> q
  | None ->
      Alcotest.failf "no question %s among: %s" key
        (String.concat ", " (List.map (fun (q : Q.question) -> q.key) (Lazy.force asked).questions))

let decided key =
  match List.find_opt (fun (d : Q.decided) -> d.d_key = key) (Lazy.force asked).decided with
  | Some d -> d
  | None -> Alcotest.failf "%s is not decided" key

let not_asked key =
  Alcotest.(check bool)
    (key ^ " is not asked") false
    (List.exists (fun (q : Q.question) -> q.key = key) (Lazy.force asked).questions)

let yes key =
  Alcotest.(check string) (key ^ ": yes") "yes" (Q.string_of_answer (question key).answer)

let proved_no key =
  Alcotest.(check bool) (key ^ ": no, proved") true ((question key).answer = Q.No_proved)

let test_families () =
  (* after a terminal state *)
  proved_no "after:Closed:emit:Notify";
  (* twice, and again before the state changes *)
  yes "twice:Charge";
  proved_no "twice:Archive";
  (* no again-in-state question when twice is no *)
  not_asked "again-in-state:Archive";
  proved_no "again-in-state:Charge";
  (* re-entering *)
  yes "reenter:Open";
  yes "reenter:Cancelled";
  (* reaching *)
  yes "reach:Cancelled:Paid";
  yes "reach:Paid:Closed";
  (* monotonicity *)
  yes "increase:tries";
  proved_no "decrease:tries";
  proved_no "decrease:credit"

let test_yes_has_a_path () =
  match (question "twice:Charge").answer with
  | Yes path ->
      Alcotest.(check (list string))
        "the shortest path charges, cancels, retries and charges again"
        [ "Pay"; "Cancel"; "Retry"; "Pay" ]
        (List.map (fun (s : Ears.Finding.step) -> s.event) path.steps);
      Alcotest.(check (option string))
        "the last rule" (Some "T-02") (question "twice:Charge").last_rule
  | No_proved | No_within _ -> Alcotest.fail "expected a path"

let test_decided () =
  let d = decided "after:Closed:emit:Charge" in
  Alcotest.(check (list string)) "the forbidden emission decides it" [ "T-06" ] d.by;
  not_asked "after:Closed:emit:Charge";
  Alcotest.(check (list string))
    "terminal decides entering" [ "terminal" ] (decided "after:Closed:enter").by;
  Alcotest.(check (list string)) "and re-entering" [ "terminal" ] (decided "reenter:Closed").by;
  Alcotest.(check (list string))
    "a rule written for the move" [ "T-04" ] (decided "reach:Cancelled:Open").by;
  not_asked "reach:Cancelled:Open"

let test_decided_by_temporal_rule () =
  let spec =
    parse_string
      (ticket_source
     ^ "[T-08] After Charge is emitted, the system shall never emit Charge or Notify.\n")
  in
  let r = Q.ask ~guarantee_budget_ms:0 spec in
  Alcotest.(check bool)
    "twice:Charge is not asked" false
    (List.exists (fun (q : Q.question) -> q.key = "twice:Charge") r.questions);
  match List.find_opt (fun (d : Q.decided) -> d.d_key = "twice:Charge") r.decided with
  | Some d -> Alcotest.(check (list string)) "by the stricter rule" [ "T-08" ] d.by
  | None -> Alcotest.fail "twice:Charge is not decided"

let test_marked_state () =
  let r = Q.ask ~guarantee_budget_ms:0 ~marked:[ "Cancelled" ] (Lazy.force ticket) in
  let q = List.find (fun (q : Q.question) -> q.key = "after:Cancelled:emit:Charge") r.questions in
  Alcotest.(check string) "a cancelled ticket can be charged" "yes" (Q.string_of_answer q.answer);
  Alcotest.(check string)
    "the marked state's questions rank first" "after-state"
    (Q.string_of_family (List.hd r.questions).family);
  Alcotest.(check bool) "it says why" true (List.mem "Cancelled is marked" q.why)

let test_ranking () =
  let qs = (Lazy.force asked).questions in
  Alcotest.(check string) "a duplicate irreversible command first" "twice:Charge" (List.hd qs).key;
  Alcotest.(check bool)
    "the name that sounds final ranks up" true
    (List.mem "Cancelled sounds final" (question "reach:Cancelled:Paid").why);
  Alcotest.(check bool)
    "going back ranks up" true
    (List.mem "Paid comes before Cancelled" (question "reach:Cancelled:Paid").why);
  let first_no = List.length (List.filter (fun (q : Q.question) -> Q.says_yes q.answer) qs) in
  Alcotest.(check bool)
    "every yes before every no" true
    (List.for_all
       (fun (q : Q.question) -> Q.says_yes q.answer)
       (List.filteri (fun i _ -> i < first_no) qs))

(* Pasting the suggested rules: each lints and is broken by the path its
   question shows (the same rule fires in the last step) *)
let check_suggestions source =
  let spec = parse_string source in
  let r = Q.ask ~guarantee_budget_ms:0 spec in
  let shown = R.shown spec r in
  let rules =
    List.filter_map
      (fun ((q : Q.question), id) ->
        match (q.answer, Option.bind id (fun id -> Q.suggested_rule ~id q)) with
        | Yes _, Some rule -> Some (Option.get id, rule, q)
        | Yes _, None | (No_proved | No_within _), _ -> None)
      shown.questions
  in
  Alcotest.(check bool) "some rule is suggested" true (rules <> []);
  let extended = source ^ "\n" ^ String.concat "\n" (List.map (fun (_, r, _) -> r) rules) ^ "\n" in
  let findings = Lint.Z3_check.check_spec (parse_string extended) in
  List.iter
    (fun (id, rule, (q : Q.question)) ->
      match
        List.find_opt
          (fun (f : Ears.Finding.finding) ->
            f.kind = Ears.Finding.TemporalViolation && List.hd f.rule_ids = id)
          findings
      with
      | Some f ->
          (* both are shortest paths, so equally long; with several
             equally short ones, lint may show another *)
          let steps = Option.map (fun (p : Ears.Finding.counterexample) -> List.length p.steps) in
          let shown = match q.answer with Yes p -> Some p | No_proved | No_within _ -> None in
          Alcotest.(check (option int))
            (rule ^ ": broken by as short a path")
            (steps shown) (steps f.counterexample)
      | None ->
          Alcotest.failf "%s is not reported broken:\n%s" rule
            (String.concat "\n" (List.map Ears.Finding.format_finding findings)))
    rules

let test_suggestions_are_broken () =
  check_suggestions ticket_source;
  (* here the shortest path is the only one: lint shows it *)
  let extended =
    ticket_source ^ "[T-08] After Charge is emitted, the system shall never emit Charge.\n"
  in
  let f =
    List.find
      (fun (f : Ears.Finding.finding) -> f.kind = Ears.Finding.TemporalViolation)
      (Lint.Z3_check.check_spec (parse_string extended))
  in
  match ((question "twice:Charge").answer, f.counterexample) with
  | Yes shown, Some found ->
      let events (p : Ears.Finding.counterexample) =
        List.map (fun (s : Ears.Finding.step) -> s.event) p.steps
      in
      Alcotest.(check (list string)) "the same path" (events shown) (events found)
  | (Yes _ | No_proved | No_within _), _ -> Alcotest.fail "expected two paths"

let read path = In_channel.with_open_bin path In_channel.input_all

let test_suggestions_on_examples () =
  List.iter
    (fun file -> check_suggestions (read file))
    [ "../examples/escrow/escrow.orthos"; "../examples/order_saga/shipment.orthos" ]

let test_fresh_ids () =
  Alcotest.(check (list string))
    "after the highest" [ "T-08"; "T-09" ]
    (Q.fresh_ids (Lazy.force ticket) 2)

(* --- Recorded answers --- *)

let test_recorded_hides () =
  let spec = Lazy.force ticket in
  let r = Q.ask ~guarantee_budget_ms:0 ~recorded:[ ("twice:Charge", true) ] spec in
  let q = List.find (fun (q : Q.question) -> q.key = "twice:Charge") r.questions in
  Alcotest.(check bool) "settled" true (Q.settled q);
  Alcotest.(check bool)
    "not shown" false
    (List.exists (fun ((q : Q.question), _) -> q.key = "twice:Charge") (R.shown spec r).questions);
  Alcotest.(check bool)
    "shown with --all" true
    (List.exists
       (fun ((q : Q.question), _) -> q.key = "twice:Charge")
       (R.shown ~all:true spec r).questions)

let test_changed_answer_resurfaces () =
  let spec = Lazy.force ticket in
  let r =
    Q.ask ~guarantee_budget_ms:0
      ~recorded:[ ("decrease:tries", false); ("reenter:Open", false) ]
      spec
  in
  Alcotest.(check string) "the changed answer ranks first" "reenter:Open" (List.hd r.questions).key;
  Alcotest.(check bool) "it is not settled" false (Q.settled (List.hd r.questions));
  let tries = List.find (fun (q : Q.question) -> q.key = "decrease:tries") r.questions in
  Alcotest.(check bool) "an answer that still holds is settled" true (Q.settled tries)

let test_answers_file () =
  let open Reports.Answers in
  let t = record (empty ~spec:"ticket.orthos") (question "twice:Charge") in
  Alcotest.(check string)
    "next to the spec" "a/ticket.questions.json" (default_path "a/ticket.orthos");
  (match of_string (to_string t) with
  | Ok back ->
      Alcotest.(check (list (pair string bool)))
        "round trip"
        [ ("twice:Charge", true) ]
        (recorded back)
  | Error e -> Alcotest.fail e);
  (match
     of_string {|{"version": 1, "spec": "x", "answers": [{"question": "a", "answer": "maybe"}]}|}
   with
  | Error e ->
      Alcotest.(check bool) "says what is wrong" true (contains "\"maybe\", not yes or no" e)
  | Ok _ -> Alcotest.fail "accepted a bad answer");
  match of_string "{" with
  | Error e -> Alcotest.(check bool) "bad JSON" true (contains "not valid JSON" e)
  | Ok _ -> Alcotest.fail "accepted"

let test_cli_accept () =
  let spec = temp_spec ticket_source in
  let answers = Reports.Answers.default_path spec in
  let code, _, err = run [ "harden"; "--only"; "questions"; spec; "--accept"; "twice:Charge" ] in
  if code <> 0 then Alcotest.failf "exit %d: %s" code err;
  Alcotest.(check bool) "the answers file is written" true (Sys.file_exists answers);
  let _, out, _ = run [ "harden"; "--only"; "questions"; spec ] in
  Alcotest.(check bool)
    "the accepted question is not shown" false
    (contains "Can Charge be emitted twice" out);
  let code, _, err = run [ "harden"; "--only"; "questions"; spec; "--accept"; "no:such" ] in
  Alcotest.(check int) "an unknown key fails" 1 code;
  Alcotest.(check bool) "and says so" true (contains "no question with the key no:such" err);
  let code, _, err = run [ "harden"; "--only"; "questions"; spec; "--after"; "Nowhere" ] in
  Alcotest.(check int) "an unknown state fails" 1 code;
  Alcotest.(check bool) "and names it" true (contains "Nowhere" err);
  Sys.remove answers

let test_cli_json () =
  let spec = temp_spec ticket_source in
  let code, out, err = run [ "harden"; "--only"; "questions"; spec; "--format"; "json" ] in
  if code <> 0 then Alcotest.failf "exit %d: %s" code err;
  let json = Yojson.Safe.from_string out in
  let open Yojson.Safe.Util in
  Alcotest.(check string) "the command" "questions" (to_string (member "command" json));
  let first = List.hd (to_list (member "questions" json)) in
  Alcotest.(check string) "the first question" "twice:Charge" (to_string (member "key" first));
  Alcotest.(check string) "its answer" "yes" (to_string (member "answer" first));
  Alcotest.(check string)
    "its suggested rule" "[T-08] After Charge is emitted, the system shall never emit Charge."
    (to_string (member "suggested_rule" first));
  Alcotest.(check bool) "a counterexample" true (member "counterexample" first <> `Null);
  Alcotest.(check bool) "the decided questions" true (to_list (member "decided" json) <> [])

(* --- Unstated guarantees --- *)

let guarantee_texts spec = List.map (fun (g : G.t) -> G.rule_text spec ~id:"X" g) (G.find spec)

let test_guarantees_found () =
  let spec = Lazy.force ticket in
  let texts = guarantee_texts spec in
  let has t = List.mem t texts in
  Alcotest.(check bool)
    ("a paid ticket is paid: " ^ String.concat " | " texts)
    true
    (has "[X] While in Paid, Ticket shall have paid.");
  Alcotest.(check bool)
    "not the stated invariant" false
    (has "[X] Every Ticket shall have tries >= 0.");
  Alcotest.(check bool)
    "nothing about an unreachable state" true
    (List.for_all (fun (g : G.t) -> g.state <> Some "Nowhere") (G.find spec))

let test_guarantees_are_proved () =
  let spec = Lazy.force ticket in
  let gs = G.find spec in
  let ids = List.mapi (fun i _ -> Printf.sprintf "T-%d" (50 + i)) gs in
  let extended =
    ticket_source
    ^ String.concat "\n" (List.map2 (fun id g -> G.rule_text spec ~id g) ids gs)
    ^ "\n"
  in
  let findings = Lint.Z3_check.check_spec (parse_string extended) in
  let about_them =
    List.filter
      (fun (f : Ears.Finding.finding) ->
        List.exists (fun id -> List.mem id ids) f.rule_ids
        && f.kind <> Ears.Finding.RedundantInvariant
        && f.kind <> Ears.Finding.DeadTransition)
      findings
  in
  Alcotest.(check (list string))
    "pasted, lint proves every one" []
    (List.map Ears.Finding.format_finding about_them)

let test_no_guarantee_when_stated () =
  let spec = parse_string (ticket_source ^ "[T-09] While in Paid, Ticket shall have paid.\n") in
  Alcotest.(check bool)
    "a stated fact is not repeated" false
    (List.mem "[X] While in Paid, Ticket shall have paid." (guarantee_texts spec))

let test_guarantees_skip_unrelated_fields () =
  (* tries and credit are both 0 in Open, but no rule relates them *)
  let texts = guarantee_texts (Lazy.force ticket) in
  Alcotest.(check bool)
    "no coincidental relation" false
    (List.exists (fun t -> contains "tries <= credit" t || contains "credit <= tries" t) texts)

(* A pure function in a guard or update keeps Spacer from running at all
   (it does not take uninterpreted functions); the answers are still
   proved, by the invariants and unreachable states that are inductive
   together, with the contract instantiated at each call *)
let test_proved_without_spacer () =
  let spec =
    parse_string
      {|domain Sub {
  entity Sub { paid: Int, used: Int, refunded: Int }
  states { Active, Cancelled, Closed }
  initial Active where paid > 0 and used == 0 and refunded == 0
  terminal Closed
  events { Use, Cancel, Settle }
  commands { PayOut(amount: Int) irreversible }
  pure fn refund(paid: Int, used: Int) -> Int
    requires 0 <= paid and 0 <= used
    ensures 0 <= result and result <= paid
}

[S-01] Every Sub shall have 0 <= refunded and refunded <= paid and used >= 0.
[S-02] When Use occurs, if status == Active, the system shall stay and set used = used + 1.
[S-03] When Cancel occurs, if status == Active, the system shall transition to Cancelled.
[S-04] When Settle occurs, if status == Cancelled,
       the system shall transition to Closed
       and set refunded = refund(paid, used)
       and emit PayOut(refund(paid, used)).
|}
  in
  let r = Q.ask spec in
  let answer key =
    match List.find_opt (fun (q : Q.question) -> q.key = key) r.questions with
    | Some q -> q.answer
    | None -> Alcotest.failf "no question %s" key
  in
  List.iter
    (fun key ->
      match answer key with
      | No_proved -> ()
      | No_within n -> Alcotest.failf "%s: only bounded, to %d steps" key n
      | Yes _ -> Alcotest.failf "%s: yes" key)
    [ "decrease:used"; "twice:PayOut"; "reach:Cancelled:Active" ]

(* Conservation: what is refunded and what remains add up to what was
   captured. The three are related by the initial condition and by one
   refund moving the same amount between two of them *)
let capture_source =
  {|domain Capture {
  entity Capture { captured: Int, refunded: Int, remaining: Int }
  states { Open, Closed }
  initial Open where captured > 0 and refunded == 0 and remaining == captured
  terminal Closed
  events { Refund(amount: Int), Close }
  commands { PayBack(amount: Int) irreversible }
}

[C-01] When Refund(amount) occurs, if status == Open and amount > 0 and amount <= remaining,
       the system shall stay and set refunded = refunded + amount, remaining = remaining - amount
       and emit PayBack(amount).
[C-02] When Close occurs, if status == Open, the system shall transition to Closed.
|}

let test_sum_guarantee () =
  let spec = parse_string capture_source in
  match guarantee_texts spec with
  | first :: _ ->
      Alcotest.(check string)
        "conservation first" "[X] Every Capture shall have refunded + remaining == captured." first
  | [] -> Alcotest.fail "no guarantee"

(* What the spec proves never happens after a terminal state, or twice, is
   offered as temporal rules: one per state, and the rules lint proves
   once pasted *)
let test_temporal_guarantees () =
  let spec = parse_string capture_source in
  let gs = Q.temporal_guarantees (Q.ask spec) in
  let texts = List.mapi (fun i g -> Q.temporal_rule ~id:(Printf.sprintf "C-%02d" (i + 10)) g) gs in
  Alcotest.(check (list string))
    "the guarantees"
    [ "[C-10] After Closed, the system shall never emit PayBack." ]
    texts;
  let pasted = parse_string (capture_source ^ String.concat "\n" texts ^ "\n") in
  let r = Lint.Z3_check.lint pasted in
  Alcotest.(check bool)
    "proved once pasted" true
    (List.exists
       (fun (e : Ears.Finding.evidence) ->
         e.subject = Rule "C-10"
         && match e.level with Proved _ -> true | Bounded _ | Violated -> false)
       (Option.value r.evidence ~default:[]))

(* FIND-08: recognised patterns ask their own questions, with a reason that names the pattern *)
let pattern_question spec key =
  let r = Lint.Questions.ask ~depth:6 (parse_string spec) in
  match List.find_opt (fun (q : Lint.Questions.question) -> q.key = key) r.questions with
  | Some q -> q
  | None -> Alcotest.failf "%s is asked" key

let check_yes (q : Lint.Questions.question) ~family ~events =
  Alcotest.(check string) (q.key ^ " family") family (Lint.Questions.string_of_family q.family);
  match q.answer with
  | Yes path ->
      Alcotest.(check (list string))
        (q.key ^ " path") events
        (List.map (fun (s : Ears.Finding.step) -> s.event) path.steps);
      Alcotest.(check bool)
        (q.key ^ " names the pattern") true
        (List.exists (fun w -> Test_util.contains_substring ~sub:(family ^ ":") w) q.why)
  | No_proved | No_within _ -> Alcotest.failf "%s: yes" q.key

let test_saga_pattern () =
  let spec =
    {|
domain Booking {
  entity Booking { n: Int }
  states { New, Held, Confirmed, Cancelled }
  initial New
  terminal Confirmed, Cancelled
  events { Hold, Confirm, Cancel }
  commands { ChargeCard irreversible, RefundCard irreversible }
}

[B-01] When Hold occurs, if status == New, the system shall transition to Held and emit ChargeCard.
[B-02] When Confirm occurs, if status == Held, the system shall transition to Confirmed.
[B-03] When Cancel occurs, if status == New, the system shall transition to Cancelled.
[B-04] When Cancel occurs, if status == Held, the system shall transition to Cancelled.
|}
  in
  check_yes
    (pattern_question spec "saga:ChargeCard:Cancelled")
    ~family:"saga" ~events:[ "Hold"; "Cancel" ];
  let fixed =
    Str.global_replace
      (Str.regexp_string "if status == Held, the system shall transition to Cancelled.")
      "if status == Held, the system shall transition to Cancelled and emit RefundCard." spec
  in
  let q = pattern_question fixed "saga:ChargeCard:Cancelled" in
  Alcotest.(check bool) "compensated: no" false (Lint.Questions.says_yes q.answer)

let test_lease_pattern () =
  check_yes
    (pattern_question
       {|
domain Seat {
  entity Seat { n: Int }
  states { Open, Holding, Done }
  initial Open
  terminal Done
  events { Hold, Free, Finish }
  commands { ReserveSeat, ReleaseSeat }
}

[S-01] When Hold occurs, if status == Open, the system shall transition to Holding and emit ReserveSeat.
[S-02] When Free occurs, if status == Holding, the system shall transition to Open and emit ReleaseSeat.
[S-03] When Finish occurs, if status == Holding, the system shall transition to Done.
|}
       "lease:ReserveSeat:ReleaseSeat")
    ~family:"lease" ~events:[ "Hold"; "Finish" ]

let test_recurring_pattern () =
  check_yes
    (pattern_question
       {|
domain Plan {
  entity Plan { n: Int }
  states { Active, Cancelled, Ended }
  initial Active
  terminal Ended
  events { Renew, Cancel, End }
  commands { ChargeMonthly }
}

[P-01] When Renew occurs, if status != Ended, the system shall stay and emit ChargeMonthly.
[P-02] When Cancel occurs, if status == Active, the system shall transition to Cancelled.
[P-03] When End occurs, if status == Cancelled, the system shall transition to Ended.
|}
       "recurring:Cancelled:ChargeMonthly")
    ~family:"recurring" ~events:[ "Cancel"; "Renew" ]

let tally_src =
  {|
domain Tally {
  entity Tally { left: Int, right: Int, total: Int }
  states { Open, Closed }
  initial Open where left == 0 and right == 0 and total == 0
  terminal Closed
  events { Left, Right, Close }
  commands { PersistState persists }
}

[T-01] When Left occurs, if status == Open,
       the system shall stay and set left = left + 1, total = total + 1.
[T-02] When Right occurs, if status == Open,
       the system shall stay and set right = right + 1, total = total + 1.
[T-03] When Close occurs, if status == Open,
       the system shall transition to Closed and emit PersistState.
|}

let tally_log =
  {|{"entity_id":"t-1","event":"Left"}
{"entity_id":"t-1","event":"Right"}
{"entity_id":"t-1","event":"Left"}
{"entity_id":"t-1","event":"Close"}
{"entity_id":"t-2","event":"Right"}
|}

let guarantee_texts spec (r : Lint.Questions.result) =
  List.map (fun g -> Lint.Guarantees.rule_text spec ~id:"X" g) r.guarantees

(* FIND-03: facts a production log shows are candidates too, shown only when proved. The three
   fields are never related by one expression, so no template finds the sum. *)
let test_observed_guarantees () =
  let spec = parse_string tally_src in
  let sum = "[X] Every Tally shall have left + right == total." in
  let without = Lint.Questions.ask ~depth:4 spec in
  Alcotest.(check bool)
    "no template finds the sum" false
    (List.mem sum (guarantee_texts spec without));
  let observed =
    List.map
      (fun (l, r, t, status) ->
        { Lint.Observed.status; ints = [ ("left", l); ("right", r); ("total", t) ]; bools = [] })
      [ (0, 0, 0, "Open"); (1, 0, 1, "Open"); (1, 1, 2, "Open"); (2, 1, 3, "Closed") ]
  in
  let r = Lint.Questions.ask ~depth:4 ~observed spec in
  let texts = guarantee_texts spec r in
  Alcotest.(check bool) "the log suggests it, and it is proved" true (List.mem sum texts);
  Alcotest.(check bool)
    "an observed bound the spec does not guarantee is not shown" false
    (List.exists (fun t -> Test_util.contains_substring ~sub:"<= 3" t) texts)

let test_cli_questions_log () =
  let dir = Filename.get_temp_dir_name () in
  let spec = Filename.concat dir "tally_find03.orthos"
  and log = Filename.concat dir "tally_find03.jsonl" in
  let out = Filename.temp_file "orthos" ".json" in
  Out_channel.with_open_bin spec (fun oc -> output_string oc tally_src);
  Out_channel.with_open_bin log (fun oc -> output_string oc tally_log);
  let code =
    Sys.command
      (Printf.sprintf
         "../bin/main.exe harden --only questions --format json --log %s %s >%s 2>/dev/null" log
         spec out)
  in
  Alcotest.(check int) "exits 0" 0 code;
  let json = Yojson.Safe.from_file out in
  List.iter Sys.remove [ spec; log; out ];
  let rules =
    Yojson.Safe.Util.(json |> member "guarantees" |> to_list |> List.map (member "rule"))
    |> List.map Yojson.Safe.Util.to_string
  in
  Alcotest.(check bool)
    "the sum is among the guarantees" true
    (List.exists (Test_util.contains_substring ~sub:"left + right == total") rules)

let () =
  Alcotest.run "orthos harden --only questions"
    [
      ( "questions",
        [
          Alcotest.test_case "each family is asked and answered" `Quick test_families;
          Alcotest.test_case "a yes comes with the shortest path" `Quick test_yes_has_a_path;
          Alcotest.test_case "what the spec decides is not asked" `Quick test_decided;
          Alcotest.test_case "a stricter temporal rule decides" `Quick test_decided_by_temporal_rule;
          Alcotest.test_case "marked states are asked about" `Quick test_marked_state;
          Alcotest.test_case "surprising answers first" `Quick test_ranking;
          Alcotest.test_case "suggested rules lint and are broken by the path" `Quick
            test_suggestions_are_broken;
          Alcotest.test_case "suggested rules on the examples" `Slow test_suggestions_on_examples;
          Alcotest.test_case "fresh rule IDs" `Quick test_fresh_ids;
          Alcotest.test_case "proved without Spacer" `Quick test_proved_without_spacer;
        ] );
      ( "answers",
        [
          Alcotest.test_case "a recorded answer hides the question" `Quick test_recorded_hides;
          Alcotest.test_case "a changed answer brings it back first" `Quick
            test_changed_answer_resurfaces;
          Alcotest.test_case "the answers file" `Quick test_answers_file;
          Alcotest.test_case "orthos harden --only questions --accept" `Quick test_cli_accept;
          Alcotest.test_case "orthos harden --only questions --format json" `Quick test_cli_json;
        ] );
      ( "guarantees",
        [
          Alcotest.test_case "found" `Quick test_guarantees_found;
          Alcotest.test_case "lint proves them once pasted" `Quick test_guarantees_are_proved;
          Alcotest.test_case "stated facts are not repeated" `Quick test_no_guarantee_when_stated;
          Alcotest.test_case "no relation between unrelated fields" `Quick
            test_guarantees_skip_unrelated_fields;
          Alcotest.test_case "a sum: conservation" `Quick test_sum_guarantee;
          Alcotest.test_case "temporal guarantees" `Quick test_temporal_guarantees;
          Alcotest.test_case "guarantees observed in a log (FIND-03)" `Quick
            test_observed_guarantees;
          Alcotest.test_case "CLI questions --log (FIND-03)" `Quick test_cli_questions_log;
          Alcotest.test_case "saga pattern (FIND-08)" `Quick test_saga_pattern;
          Alcotest.test_case "lease pattern (FIND-08)" `Quick test_lease_pattern;
          Alcotest.test_case "recurring pattern (FIND-08)" `Quick test_recurring_pattern;
        ] );
    ]
