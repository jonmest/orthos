open Ears.Ast
open Ears.Finding
open Lint.Z3_check
open Test_util

(* [hit] is the Hit rule, [extra] more rules *)
let session_src ?(hit = {|if status != Closed, the system shall stay and set hits = hits + 1|})
    ?(extra = "") () =
  Printf.sprintf
    {|
domain Session {
  entity Session { hits: Int }
  states { Active, Paused, Closed }
  initial Active where hits == 0
  terminal Closed
  events { Hit, Ping, Pause, Resume, Close }
  commands { Pong(hits: Int) }
}

[S-01] Every Session shall have hits >= 0.
[S-02] When Hit occurs, %s.
[S-03] When Hit occurs, if status == Closed,
       the system shall ignore because "a closed session counts nothing".
[S-04] When Ping occurs, the system shall stay and emit Pong(hits).
[S-05] When Pause occurs, if status == Active, the system shall transition to Paused.
[S-06] When Pause occurs, if status != Active, the system shall reject with "not active".
[S-07] When Resume occurs, if status == Paused, the system shall transition to Active.
[S-08] When Resume occurs, if status != Paused, the system shall reject with "not paused".
[S-09] When Close occurs, if status != Closed, the system shall transition to Closed.
[S-10] When Close occurs, if status == Closed, the system shall ignore because "already closed".
%s|}
    hit extra

let test_stay_parse_and_check () =
  let spec = parse_string (session_src ()) in
  (match (List.nth spec.rules 1).kind with
  | EventDriven { outcome = Transition { target = Stay; updates = [ ("hits", _) ]; _ }; _ } -> ()
  | _ -> Alcotest.fail "S-02 should stay and set hits");
  (match (List.nth spec.rules 3).kind with
  | EventDriven { outcome = Transition { target = Stay; updates = []; commands = [ _ ] }; _ } -> ()
  | _ -> Alcotest.fail "S-04 should stay and emit Pong");
  (* Ping stays in the terminal Closed too, but changes nothing there, so
     it is no terminal exit; Hit in Closed is ignored *)
  expect_no_findings (check_spec spec)

let test_stay_terminal_exit () =
  (* Counting hits in Closed changes the state of a terminal state *)
  let fs =
    check_spec (parse_string (session_src ~hit:"the system shall stay and set hits = hits + 1" ()))
  in
  let f = the_finding TerminalExit fs in
  Alcotest.(check (list string)) "rule" [ "S-02" ] f.rule_ids;
  Alcotest.(check bool) "error" true (f.severity = Error);
  check_message f "changes the state in terminal state Closed";
  Alcotest.(check (list string))
    "path"
    [ "Close -> S-09"; "Hit -> S-02" ]
    (outcomes (the_counterexample f));
  Alcotest.(check value)
    "still Closed" (State "Closed")
    (final_value (the_counterexample f) "status");
  (* S-02 and S-03 both hold in Closed: S-02 has no state condition *)
  Alcotest.(check (list string))
    "overlap" [ "S-02"; "S-03" ] (the_finding OverlappingGuards fs).rule_ids;
  (* An update that keeps the value is no change *)
  Alcotest.(check int)
    "no-op update" 0
    (List.length
       (List.filter
          (fun f -> f.kind = TerminalExit)
          (check_spec
             (parse_string (session_src ~hit:"the system shall stay and set hits = hits" ())))))

let test_stay_bmc_and_dead () =
  (* Hits in Paused keep it Paused, so the count grows there *)
  let spec =
    parse_string (session_src ~extra:"[S-11] While in Paused, Session shall have hits < 2.\n" ())
  in
  let f =
    match
      List.filter
        (fun f -> f.kind = InvariantViolation && List.hd f.rule_ids = "S-02")
        (check_spec spec)
    with
    | [ f ] -> f
    | fs -> Alcotest.failf "expected one violation by S-02:\n%s" (show_findings fs)
  in
  Alcotest.(check (list string)) "rules" [ "S-02"; "S-11" ] f.rule_ids;
  let c = the_counterexample f in
  Alcotest.(check (list string))
    "pause and two hits, in some order"
    [ "Hit -> S-02"; "Hit -> S-02"; "Pause -> S-05" ]
    (List.sort String.compare (outcomes c));
  Alcotest.(check value) "stays Paused" (State "Paused") (final_value c "status");
  Alcotest.(check value) "counted" (Int 2) (final_value c "hits");
  (* The path replays: only the last state breaks S-11 *)
  (match Traces.Trace.verify_trace spec (itf_of_counterexample c) with
  | Error [ Traces.Trace.InvariantViolation { rule_id = "S-11"; _ } ] -> ()
  | Error vs ->
      Alcotest.failf "unexpected replay violations: %s"
        (String.concat "; " (List.map Traces.Trace.string_of_violation vs))
  | Ok _ -> Alcotest.fail "replay found no violation");
  let fs =
    check_spec
      (parse_string
         (session_src
            ~extra:
              {|[S-11] When Ping occurs, if hits < 0, the system shall stay and emit Pong(hits).
|}
            ()))
  in
  Alcotest.(check (list string))
    "dead" [ "S-01"; "S-11" ]
    (sorted_ids (the_finding DeadTransition fs))

let test_stay_targets () =
  let spec = parse_string (session_src ()) in
  let has what sub text =
    if not (contains_substring ~sub text) then
      Alcotest.failf "%s: expected %S in:\n%s" what sub text
  in
  let model = Model.Ir.of_spec spec in
  let ts = Codegen.Ts.generate model in
  has "TS keeps the tag" "const nextState: SessionState = { ...state, hits: state.hits + 1n };" ts;
  has "TS stay without updates" "const nextState: SessionState = { ...state };" ts;
  let rs = Codegen.Rust.generate model in
  has "Rust keeps the status"
    "let next_state = SessionState {\n\
    \            hits: int_add(state.hits, 1),\n\
    \            ..state.clone()"
    rs;
  let ml = Codegen.Ocaml.generate model in
  has "OCaml keeps the status" "let next_state = { state with hits = (state.hits +! 1) } in" ml;
  has "OCaml stay without updates" "let next_state = state in" ml;
  let md = Reports.Doc.generate_markdown spec in
  List.iter
    (fun s -> has "doc self-loop" (Printf.sprintf "%s --> %s: Ping [S-04]" s s) md)
    [ "Active"; "Paused"; "Closed" ];
  (* S-02 stays unless closed: no loop on Closed *)
  has "doc loop where the guard allows" "Paused --> Paused: Hit [S-02]" md;
  Alcotest.(check bool)
    "no loop where the guard excludes" false
    (contains_substring ~sub:"Closed --> Closed: Hit [S-02]" md);
  has "doc outcome" "| *stays* |" md;
  let html = Reports.Viz.generate_html spec in
  has "viz self-loop" {|"from":"Paused","to":"Paused"|} html

let test_stay_trace () =
  let spec = parse_string (session_src ()) in
  let trace states =
    Printf.sprintf {|{ "states": [ %s ] }|}
      (List.mapi
         (fun i (st, hits) ->
           Printf.sprintf
             {|{ "#meta": { "index": %d }, "current": { "status": { "tag": %S }, "hits": %d }, "lastEmitted": { "#set": [] } }|}
             i st hits)
         states
      |> String.concat ", ")
  in
  (match
     Traces.Trace.verify_trace spec
       (trace [ ("Active", 0); ("Active", 1); ("Paused", 1); ("Paused", 2) ])
   with
  | Ok { transitions_checked; _ } -> Alcotest.(check int) "transitions" 3 transitions_checked
  | Error vs ->
      Alcotest.failf "unexpected violations: %s"
        (List.map Traces.Trace.string_of_violation vs |> String.concat "; "));
  (* S-02 stays, and S-07 resumes but keeps hits: neither explains a hit
     that also resumes *)
  match Traces.Trace.verify_trace spec (trace [ ("Active", 0); ("Paused", 0); ("Active", 1) ]) with
  | Error [ Traces.Trace.IllegalTransition _ ] -> ()
  | Ok _ -> Alcotest.fail "a stay rule must not explain a change of status"
  | Error vs ->
      Alcotest.failf "unexpected violations: %s"
        (List.map Traces.Trace.string_of_violation vs |> String.concat "; ")

let () =
  Alcotest.run "orthos stay"
    [
      ( "stay",
        [
          Alcotest.test_case "parse and lint" `Quick test_stay_parse_and_check;
          Alcotest.test_case "terminal states" `Quick test_stay_terminal_exit;
          Alcotest.test_case "paths and dead rules" `Quick test_stay_bmc_and_dead;
          Alcotest.test_case "every target" `Quick test_stay_targets;
          Alcotest.test_case "trace replay" `Quick test_stay_trace;
        ] );
    ]
