open Ears.Ast
open Ears.Finding
open Lint.Z3_check
open Test_util

let gate_src ?(events = "Put(v: Int), Close") ?(defines = "") rules =
  Printf.sprintf
    {|
domain Gate {
  entity Gate { lo: Int, hi: Int, n: Int }
  states { Open, Shut }
  initial Open where lo == 0 and hi == 10 and n == 0
  terminal Shut
  events { %s }
  commands { Moved(pos: Int) }
  define in_window(x: Int) = lo <= x and x <= hi
  define fits(x: Int) = in_window(x) and status == Open
%s}
%s|}
    events defines rules

let gate_rules ~put ~reject =
  Printf.sprintf
    {|
[G-01] Every Gate shall have %s.
[G-02] When Put(v: Int) occurs, if %s,
       the system shall stay and set n = v and emit Moved(v).
[G-03] When Put(v: Int) occurs, if %s,
       the system shall reject with "out of window".
[G-04] When Close occurs, if status == Open, the system shall transition to Shut.
[G-05] When Close occurs, if status == Shut, the system shall ignore because "shut".
|}
    (fst put) (snd put) reject

let gate_with_predicates =
  gate_src (gate_rules ~put:("in_window(n)", "fits(v)") ~reject:"not fits(v)")

(* The same gate, inlined by hand *)
let gate_inlined =
  gate_src
    (gate_rules
       ~put:("lo <= n and n <= hi", "lo <= v and v <= hi and status == Open")
       ~reject:"not (lo <= v and v <= hi and status == Open)")

let test_define_parse_and_elaborate () =
  let spec = parse_string gate_with_predicates in
  Alcotest.(check (list string))
    "predicates" [ "in_window"; "fits" ]
    (List.map (fun p -> p.pred_name) spec.predicates);
  expect_no_findings (typecheck gate_with_predicates);
  let elaborated = Ears.Elaborate.spec spec in
  Alcotest.(check int) "no predicates left" 0 (List.length elaborated.predicates);
  let guard (s : spec) =
    match (List.nth s.rules 1).kind with
    | EventDriven { guard = Some g; _ } -> string_of_expr g
    | _ -> Alcotest.fail "G-02 has a guard"
  in
  Alcotest.(check string)
    "inlined guard" "lo <= v and v <= hi and status == Open" (guard elaborated);
  Alcotest.(check bool) "idempotent" true (Ears.Elaborate.spec elaborated = elaborated);
  (* Every check sees exactly what the hand-inlined spec says *)
  let summary fs =
    List.filter_map
      (fun f ->
        if f.kind = Unused then None else Some (string_of_kind f.kind, f.rule_ids, f.witness))
      fs
  in
  Alcotest.(check bool)
    "same findings as inlined" true
    (summary (check_spec spec) = summary (check_spec (parse_string gate_inlined)));
  expect_no_findings (check_spec spec)

let test_define_type_errors () =
  let errors_of ?events ?(defines = "") rules =
    List.map
      (fun f -> (string_of_kind f.kind, f.message))
      (type_errors (gate_src ?events ~defines rules))
  in
  let expect what ?events ?defines rules kind sub =
    match errors_of ?events ?defines rules with
    | [ (k, msg) ] when k = kind && contains_substring ~sub msg -> ()
    | errs ->
        Alcotest.failf "%s: expected one %s containing %S, got:\n%s" what kind sub
          (String.concat "\n" (List.map (fun (k, m) -> k ^ ": " ^ m) errs))
  in
  expect "arity" "[G-01] Every Gate shall have in_window(n, n).\n" "signature-mismatch"
    "predicate in_window takes 1 argument (x), got 2";
  expect "argument type" "[G-01] Every Gate shall have in_window(true).\n" "type-mismatch"
    "argument x of in_window is Int, but `true` is Bool";
  expect "Bool only" "[G-01] Every Gate shall have n == 0.\n"
    ~defines:"  define wide(x: Int) = x + 1\n" "type-mismatch"
    "the body of predicate wide must be Bool";
  expect "recursion" "[G-01] Every Gate shall have loop(n).\n"
    ~defines:"  define loop(x: Int) = loop(x)\n" "unknown-name" "loop cannot call predicate loop";
  expect "forward reference" "[G-01] Every Gate shall have early(n).\n"
    ~defines:"  define early(x: Int) = late(x)\n  define late(x: Int) = x > 0\n" "unknown-name"
    "early cannot call predicate late";
  expect "param shadows a field" "[G-01] Every Gate shall have pos(n).\n"
    ~defines:"  define pos(lo: Int) = lo > 0\n" "duplicate-declaration"
    "param lo of predicate pos shadows field lo";
  expect "only fields and params in scope" "[G-01] Every Gate shall have far(n).\n"
    ~defines:"  define far(x: Int) = x > v\n" "unknown-name" "unknown name v";
  expect "scalar params" "[G-01] Every Gate shall have n == 0.\n"
    ~defines:"  define empty(s: Set<Int>) = true\n" "type-mismatch"
    "param s of predicate empty is Set<Int>";
  expect "duplicate" "[G-01] Every Gate shall have fits(n).\n"
    ~defines:"  define fits(x: Int) = true\n" "duplicate-declaration"
    "predicate fits is defined twice";
  (* Inlining must not let an event param capture a field of the body *)
  expect "capture" ~events:"Put(lo: Int), Close"
    {|[G-01] Every Gate shall have in_window(n).
[G-02] When Put(lo: Int) occurs, if in_window(lo), the system shall stay and set n = lo.
|}
    "duplicate-declaration" "param lo shadows field lo, which predicate in_window reads"

let test_define_unused () =
  let warnings_of src =
    List.map (fun f -> f.message) (List.filter (fun f -> f.kind = Unused) (typecheck src))
  in
  Alcotest.(check (list string))
    "unused predicate and param"
    [
      "predicate spare is defined but never used";
      "param y of predicate spare is never used";
      "param y of predicate twice is never used";
    ]
    (warnings_of
       (gate_src
          ~defines:
            "  define spare(x: Int, y: Int) = x > 0\n  define twice(x: Int, y: Int) = x > 1\n"
          (gate_rules ~put:("in_window(n) and twice(n, n)", "fits(v)") ~reject:"not fits(v)")));
  (* A field read only through a predicate is used *)
  Alcotest.(check (list string))
    "fields used through predicates" []
    (warnings_of gate_with_predicates)

let test_define_targets () =
  let spec = parse_string gate_with_predicates in
  let has what sub text =
    if not (contains_substring ~sub text) then
      Alcotest.failf "%s: expected %S in:\n%s" what sub text
  in
  has "TS inlines"
    "if (state.lo <= event.v && event.v <= state.hi && statusOf(state) === \"Open\") {"
    (Codegen.Ts.generate (Model.Ir.of_spec spec));
  let md = Reports.Doc.generate_markdown spec in
  has "doc lists definitions" "- **`fits(x: Int)`**: `in_window(x) and status == Open`" md;
  has "doc keeps the call" "`fits(v)`" md;
  let html = Reports.Viz.generate_html spec in
  has "viz lists definitions" {|"signature":"in_window(x: Int)"|} html;
  has "viz keeps the call" {|"guard":"fits(v)"|} html;
  (* Replay evaluates the inlined predicates *)
  let trace ns =
    Printf.sprintf {|{ "states": [ %s ] }|}
      (List.mapi
         (fun i n ->
           Printf.sprintf
             {|{ "#meta": { "index": %d }, "current": { "status": { "tag": "Open" }, "lo": 0, "hi": 10, "n": %d }, "lastEmitted": { "#set": [ %s ] } }|}
             i n
             (if i = 0 then "" else {|{ "tag": "Moved" }|}))
         ns
      |> String.concat ", ")
  in
  (match Traces.Trace.verify_trace spec (trace [ 0; 4; 10 ]) with
  | Ok _ -> ()
  | Error vs ->
      Alcotest.failf "unexpected violations: %s"
        (List.map Traces.Trace.string_of_violation vs |> String.concat "; "));
  match Traces.Trace.verify_trace spec (trace [ 0; 11 ]) with
  | Error [ Traces.Trace.InvariantViolation { rule_id = "G-01"; _ } ] -> ()
  | _ -> Alcotest.fail "G-01 (in_window(n)) must fail for n = 11"

let () =
  Alcotest.run "orthos define"
    [
      ( "define",
        [
          Alcotest.test_case "parse and elaborate" `Quick test_define_parse_and_elaborate;
          Alcotest.test_case "type errors" `Quick test_define_type_errors;
          Alcotest.test_case "unused" `Quick test_define_unused;
          Alcotest.test_case "every target" `Quick test_define_targets;
        ] );
    ]
