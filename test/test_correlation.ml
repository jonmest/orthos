(* Correlated replies: [Cmd(k: T) replies A | B correlated by k]. Lint
   reports a reply to a superseded attempt that is applied to a later one
   (stale-reply, with the path: emit, emit again, apply the old reply), and
   an emission that carries a key other than the field's new value
   (correlation-mismatch). *)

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

(* With room for the solver to finish: these tests are about verdicts, not budgets, and the default
   budgets can run out on a loaded machine *)
let lint ?depth src =
  Lint.Z3_check.lint ?depth ~bmc_budget_ms:120_000 ~proof_timeout_ms:60_000 ~proof_budget_ms:120_000
    (parse_string src)

let ids = Alcotest.(list string)

let path_of f =
  match f.counterexample with
  | Some path ->
      List.map (fun (s : step) -> s.event ^ " -> " ^ string_of_step_outcome s.outcome) path.steps
  | None -> Alcotest.failf "expected a counterexample:\n%s" (format_finding f)

let correlation_levels (r : Lint.Z3_check.result) =
  List.filter_map
    (fun (e : evidence) ->
      match e.subject with
      | Correlation c -> Some (c, string_of_level e.level)
      | Rule _ | Obligation _ -> None)
    (Option.value r.evidence ~default:[])

(* A job run under a generation: Start and Restart begin a new attempt,
   and the run reports Finished or Crashed with the generation it ran
   under. [finished] and [crashed] are the event declarations, [rules]
   override the handling rules. *)
let job ?(finished = "Finished(g: Int)") ?(crashed = "Crashed(g: Int)")
    ?(start = "set gen = gen + 1 and emit Run(gen + 1)")
    ?(restart = "set gen = gen + 1 and emit Run(gen + 1)")
    ?(retry = "set gen = gen + 1 and emit Run(gen + 1)")
    ?(results =
      {|
[J-04] When Finished(g: Int) occurs,
       if status == Running and g == gen,
       the system shall transition to Done.
[J-05] When Finished(g: Int) occurs,
       if status != Running or g != gen,
       the system shall ignore because "a stale or late result".
[J-06] When Crashed(g: Int) occurs,
       if status == Running and g == gen,
       the system shall transition to Failed.
[J-07] When Crashed(g: Int) occurs,
       if status != Running or g != gen,
       the system shall ignore because "a stale or late crash".
|})
    () =
  Printf.sprintf
    {|
domain Job {
  entity Job { gen: Int }
  states { Idle, Running, Failed, Done }
  initial Idle where gen == 0
  terminal Done
  events { Start, Restart, Retry, %s, %s }
  commands { Run(gen: Int) replies Finished | Crashed correlated by gen }
}

[J-01] Every Job shall have gen >= 0.
[J-02] When Start() occurs,
       if status == Idle,
       the system shall transition to Running
       and %s.
[J-03] When Start() occurs,
       if status != Idle,
       the system shall ignore because "already started".
[J-08] When Restart() occurs,
       if status == Running,
       the system shall stay
       and %s.
[J-09] When Restart() occurs,
       if status != Running,
       the system shall ignore because "nothing is running".
[J-10] When Retry() occurs,
       if status == Failed,
       the system shall transition to Running
       and %s.
[J-11] When Retry() occurs,
       if status != Failed,
       the system shall ignore because "nothing failed".
%s|}
    finished crashed start restart retry results

(* --- Grammar and type checking --- *)

let test_parse () =
  let spec = parse_string (job ()) in
  match spec.replies with
  | [ r ] ->
      Alcotest.(check (option string)) "key" (Some "gen") r.correlation;
      Alcotest.check ids "replies" [ "Finished"; "Crashed" ] r.reply_events;
      Alcotest.(check (option string)) "correlation_of" (Some "gen") (correlation_of spec "Run");
      Alcotest.(check (option string))
        "the reply's first param carries the key" (Some "g")
        (correlation_param spec ~key:"gen" ~reply:"Finished")
  | rs -> Alcotest.failf "expected one reply declaration, got %d" (List.length rs)

let test_syntax_error () =
  let src =
    {|
domain D {
  entity D { gen: Int }
  states { A }
  initial A
  events { Done(g: Int) }
  commands { Go(gen: Int) replies Done correlated per gen }
}
|}
  in
  match Ears.Parse.spec_of_string src with
  | Ok _ -> Alcotest.fail "expected a syntax error"
  | Error e ->
      Alcotest.(check bool)
        ("names the clause: " ^ e.message)
        true
        (Test_util.contains "correlated by <field>" e.message)

let test_typecheck () =
  let check ~entity ~command =
    Ears.Typecheck.check
      (parse_string
         (Printf.sprintf
            {|
domain D {
  entity D { %s }
  states { A }
  initial A
  events { Done(g: Int) }
  commands { %s replies Done correlated by gen }
}
[D-1] When Done(g: Int) occurs, the system shall stay.
|}
            entity command))
  in
  let msg kind fs = (the kind fs).message in
  Alcotest.(check string)
    "unknown key" "command Go is correlated by gen, which is not a field of D (did you mean gem?)"
    (msg UnknownName (check ~entity:"gem: Int" ~command:"Go(gen: Int)"));
  Alcotest.(check string)
    "the command must carry the key"
    "command Go is correlated by gen, so it must carry it: declare a payload field gen: Int (Go(n: \
     Int, gen: Int))"
    (msg SignatureMismatch (check ~entity:"gen: Int" ~command:"Go(n: Int)"));
  Alcotest.(check string)
    "of the key's type"
    "command Go is correlated by gen: its payload field gen is String, but the field is Int"
    (msg SignatureMismatch (check ~entity:"gen: Int" ~command:"Go(gen: String)"));
  ignore (the TypeMismatch (check ~entity:"gen: Set<Int>" ~command:"Go(gen: Set<Int>)"));
  Alcotest.(check (list string))
    "clean" []
    (List.map (fun f -> f.message) (errors (check ~entity:"gen: Int" ~command:"Go(gen: Int)")))

(* --- stale-reply --- *)

(* Every reply checks the generation, every attempt gets a new one *)
let test_correlated_spec_is_clean () =
  let r = lint (job ()) in
  none StaleReply r.findings;
  none CorrelationMismatch r.findings;
  Alcotest.(check (list (pair string string)))
    "the correlation is proved"
    [ ("Run", "proved") ]
    (correlation_levels r)

(* A result applied whatever its generation: the result of the first run
   ends the restarted one *)
let test_unchecked_key () =
  let f =
    the StaleReply
      (lint
         (job
            ~results:
              {|
[J-04] When Finished(g: Int) occurs,
       if status == Running,
       the system shall transition to Done.
[J-05] When Finished(g: Int) occurs,
       if status != Running,
       the system shall ignore because "late".
[J-06] When Crashed(g: Int) occurs,
       if status == Running and g == gen,
       the system shall transition to Failed.
[J-07] When Crashed(g: Int) occurs,
       if status != Running or g != gen,
       the system shall ignore because "a stale or late crash".
|}
            ()))
        .findings
  in
  Alcotest.(check bool) "error" true (f.severity = Error);
  Alcotest.check ids "the applying rule, then the emitting rules" [ "J-04"; "J-02"; "J-08" ]
    f.rule_ids;
  Alcotest.(check (option string)) "event" (Some "Finished") f.about_event;
  Alcotest.check ids "emit, emit again, apply the old reply"
    [ "Start -> J-02"; "Restart -> J-08"; "Finished -> J-04" ]
    (path_of f);
  Alcotest.(check bool)
    ("message: " ^ f.message) true
    (Test_util.contains
       "J-04 applies Finished(g = 1) in step 3 to the attempt of step 2: Run was emitted with gen \
        = 1 in step 1 and again with gen = 2 in step 2"
       f.message)

(* g <= gen accepts the old generation too *)
let test_weak_key_check () =
  let r =
    lint
      (job
         ~results:
           {|
[J-04] When Finished(g: Int) occurs,
       if status == Running and g <= gen,
       the system shall transition to Done.
[J-05] When Finished(g: Int) occurs,
       if status != Running or g > gen,
       the system shall ignore because "late".
[J-06] When Crashed(g: Int) occurs,
       if status == Running and g == gen,
       the system shall transition to Failed.
[J-07] When Crashed(g: Int) occurs,
       if status != Running or g != gen,
       the system shall ignore because "a stale or late crash".
|}
         ())
  in
  ignore (the StaleReply r.findings);
  Alcotest.(check (list (pair string string)))
    "violated"
    [ ("Run", "violated") ]
    (correlation_levels r)

(* A restart that keeps the generation: the two runs' results look alike *)
let test_reused_key () =
  let fs = of_kind StaleReply (lint (job ~restart:"emit Run(gen)" ())).findings in
  Alcotest.(check (list (option string)))
    "both replies"
    [ Some "Finished"; Some "Crashed" ]
    (List.map (fun f -> f.about_event) fs);
  let f = List.hd fs in
  Alcotest.check ids "path" [ "Start -> J-02"; "Restart -> J-08"; "Finished -> J-04" ] (path_of f);
  Alcotest.(check bool)
    ("message: " ^ f.message) true
    (Test_util.contains "and again with the same gen in step 2" f.message)

(* A retry after the crash was applied may reuse the generation: the
   first attempt was answered, so no reply of it is still due *)
let test_answered_attempt_may_reuse_key () =
  let r = lint (job ~retry:"emit Run(gen)" ()) in
  none StaleReply r.findings;
  none CorrelationMismatch r.findings

(* A reply that carries no key cannot be told apart *)
let test_reply_without_key () =
  let f =
    the StaleReply
      (lint ~depth:6
         (job ~crashed:"Crashed"
            ~results:
              {|
[J-04] When Finished(g: Int) occurs,
       if status == Running and g == gen,
       the system shall transition to Done.
[J-05] When Finished(g: Int) occurs,
       if status != Running or g != gen,
       the system shall ignore because "a stale or late result".
[J-06] When Crashed() occurs,
       if status == Running,
       the system shall transition to Failed.
[J-07] When Crashed() occurs,
       if status != Running,
       the system shall ignore because "nothing is running".
|}
            ()))
        .findings
  in
  Alcotest.check ids "path" [ "Start -> J-02"; "Restart -> J-08"; "Crashed -> J-06" ] (path_of f);
  Alcotest.(check bool)
    ("message: " ^ f.message) true
    (Test_util.contains "but Crashed carries no gen" f.message
    && Test_util.contains "Crashed(g: Int, ...)" f.message)

(* --- correlation-mismatch --- *)

let test_mismatch () =
  let r = lint (job ~start:"set gen = gen + 1 and emit Run(gen)" ()) in
  let f = the CorrelationMismatch r.findings in
  Alcotest.(check bool) "error" true (f.severity = Error);
  Alcotest.check ids "the emitting rule" [ "J-02" ] f.rule_ids;
  Alcotest.check ids "its path" [ "Start -> J-02" ] (path_of f);
  Alcotest.(check bool)
    ("message: " ^ f.message) true
    (Test_util.contains "J-02 emits Run(gen) with a gen other than the value gen has after the step"
       f.message)

(* --- The CLI --- *)

let test_json () =
  let spec = Test_util.temp_spec (job ~restart:"emit Run(gen)" ()) in
  let code, out, _ = Test_util.run [ "lint"; "--format"; "json"; spec ] in
  Alcotest.(check int) "exit 1" 1 code;
  let json = Yojson.Safe.from_string out in
  let open Yojson.Safe.Util in
  let kinds =
    List.map (fun f -> f |> member "kind" |> to_string) (json |> member "findings" |> to_list)
  in
  Alcotest.(check bool) "stale-reply in the report" true (List.mem "stale-reply" kinds);
  let clean = Test_util.temp_spec (job ()) in
  let code, out, _ = Test_util.run [ "lint"; "--format"; "json"; clean ] in
  Alcotest.(check int) "exit 0" 0 code;
  let json = Yojson.Safe.from_string out in
  Alcotest.(check (list string))
    "correlation evidence" [ "Run:proved" ]
    (List.map
       (fun e ->
         (e |> member "correlation" |> to_string) ^ ":" ^ (e |> member "level" |> to_string))
       (json |> member "correlations" |> to_list))

let () =
  Alcotest.run "correlation"
    [
      ( "grammar",
        [
          Alcotest.test_case "parse" `Quick test_parse;
          Alcotest.test_case "syntax error" `Quick test_syntax_error;
          Alcotest.test_case "type check" `Quick test_typecheck;
        ] );
      ( "stale-reply",
        [
          Alcotest.test_case "correlated spec is clean" `Quick test_correlated_spec_is_clean;
          Alcotest.test_case "unchecked key" `Quick test_unchecked_key;
          Alcotest.test_case "weak key check" `Quick test_weak_key_check;
          Alcotest.test_case "reused key" `Quick test_reused_key;
          Alcotest.test_case "answered attempt may reuse its key" `Quick
            test_answered_attempt_may_reuse_key;
          Alcotest.test_case "reply without key" `Quick test_reply_without_key;
        ] );
      ("correlation-mismatch", [ Alcotest.test_case "stale emit argument" `Quick test_mismatch ]);
      ("cli", [ Alcotest.test_case "json" `Quick test_json ]);
    ]
