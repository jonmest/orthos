(* Pure functions with contracts: [pure fn f(x: Int) -> Int requires P
   ensures Q]. Lint treats each call as a value constrained by the ensures
   where the requires holds, reports calls that can break a requires
   (fn-precondition) and contracts no implementation can meet
   (unrealizable-contract); evidence that relies on a contract says so.
   Trace replay checks the calls a trace records, and diff compares contracts clause by
   clause. The generated cores are compiled and run by the compile harness
   (test/compile/run.sh). *)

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

let lint src = Lint.Z3_check.lint (parse_string src)
let subscription_file = "../examples/subscription/subscription.orthos"
let subscription = In_channel.with_open_bin subscription_file In_channel.input_all

(* The subscription spec with [before] replaced by [after] *)
let variant before after =
  match Str.bounded_full_split (Str.regexp_string before) subscription 2 with
  | [ Str.Text a; Str.Delim _; Str.Text b ] -> a ^ after ^ b
  | _ -> Alcotest.failf "no %S in the subscription spec" before

let requires =
  "requires 0 <= paid and period_days > 0 and 0 <= used_days and used_days <= period_days"

let ensures = "ensures 0 <= result and result <= paid"

let level_of id (r : Lint.Z3_check.result) =
  List.find_map
    (fun (e : evidence) ->
      match e.subject with
      | Rule r when r = id -> Some e.level
      | Rule _ | Obligation _ | Correlation _ -> None)
    (Option.value r.evidence ~default:[])

let is_proved = function Some (Proved _) -> true | Some (Bounded _ | Violated) | None -> false

(* --- Declarations and type checking --- *)

let test_parse () =
  let spec = parse_string subscription in
  match spec.fns with
  | [ f ] ->
      Alcotest.(check string) "name" "refund" f.fn_name;
      Alcotest.(check (list string))
        "params"
        [ "paid"; "used_days"; "period_days" ]
        (List.map fst f.fn_params);
      (* each top-level conjunct is a clause of its own *)
      Alcotest.(check int) "requires clauses" 4 (List.length f.fn_requires);
      Alcotest.(check int) "ensures clauses" 2 (List.length f.fn_ensures)
  | fns -> Alcotest.failf "expected one pure function, got %d" (List.length fns)

let type_errors src =
  List.filter (fun f -> f.severity = Error) (Ears.Typecheck.check (parse_string src))

let test_type_errors () =
  let expect kind fragment src =
    let errors = type_errors src in
    match List.filter (fun f -> f.kind = kind && Test_util.contains fragment f.message) errors with
    | _ :: _ -> ()
    | [] ->
        Alcotest.failf "expected a %s error mentioning %S, got:\n%s" (string_of_kind kind) fragment
          (show errors)
  in
  expect SignatureMismatch "takes 3 arguments"
    (variant "PayOut(refund(paid, used_days, period_days))" "PayOut(refund(paid, used_days))");
  expect TypeMismatch "argument paid of refund"
    (variant "set refunded = refund(paid," "set refunded = refund(true,");
  expect UnknownName "may read only" (variant requires (requires ^ " and result >= 0"));
  expect UnknownName "may read only" (variant ensures (ensures ^ " and result <= refunded"));
  expect UnknownName "may not call one" (variant ensures (ensures ^ " and refund(paid, 0, 1) >= 0"));
  expect TypeMismatch "Int, Bool or enum"
    (variant "pure fn refund(paid: Int," "pure fn refund(paid: String,");
  expect TypeMismatch "must be Bool" (variant ensures "ensures result + 1");
  expect TypeMismatch "state the range in its requires (`0 <= days and days <= 365`)"
    ( variant "pure fn refund(paid: Int,"
        "pure fn length(days: Days) -> Int ensures result >= 0\n  pure fn refund(paid: Int,"
    |> fun src ->
      let a, b =
        match Str.bounded_full_split (Str.regexp_string "domain Subscription {\n") src 2 with
        | [ Str.Text a; Str.Delim _; Str.Text b ] -> (a, b)
        | _ -> Alcotest.fail "no domain block"
      in
      a ^ "domain Subscription {\n  type Days = Int in 0..365\n" ^ b );
  expect DuplicateDeclaration "has the name of a built-in"
    (variant "pure fn refund(paid: Int, used_days: Int, period_days: Int) -> Int"
       "pure fn refund(paid: Int, used_days: Int, period_days: Int) -> Int\n\
       \  requires true\n\
       \  pure fn add(x: Int) -> Int")

let test_unused_fn () =
  let src =
    variant "// The share of"
      "pure fn bonus(days: Int) -> Int ensures result >= 0\n  // The share of"
  in
  let f = the Unused (Ears.Typecheck.check (parse_string src)) in
  Alcotest.(check bool) "names bonus" true (Test_util.contains "bonus" f.message)

(* --- Proof under a contract --- *)

let test_proof_assumes_contract () =
  let r = lint subscription in
  Alcotest.(check (list string))
    "no errors or warnings" []
    (List.map format_finding (List.filter (fun f -> f.severity <> Note) r.findings));
  Alcotest.(check bool) "SUB-01 proved" true (is_proved (level_of "SUB-01" r));
  let spec = parse_string subscription in
  let rule id = List.find (fun (r : rule) -> r.id = id) spec.rules in
  Alcotest.(check (list string))
    "SUB-01 assumes refund's contract" [ "refund" ]
    (contracts_assumed spec (rule "SUB-01"));
  Alcotest.(check (list string))
    "SUB-02 assumes nothing" []
    (contracts_assumed spec (rule "SUB-02"))

(* Without [result <= paid], the refund can exceed what was paid: the path
   ends with the call and the result that breaks SUB-01 *)
let test_mutation_breaks_proof () =
  let r = lint (variant ensures "ensures 0 <= result") in
  let f = the InvariantViolation r.findings in
  Alcotest.(check (list string)) "rules" [ "SUB-06"; "SUB-01" ] f.rule_ids;
  match f.counterexample with
  | Some { steps; _ } -> (
      match List.rev steps with
      | last :: _ -> (
          Alcotest.(check string) "settles" "Settle" last.event;
          match last.calls with
          | [ { fn = "refund"; args = [ Int paid; _; _ ]; result = Int result } ] ->
              Alcotest.(check bool) "refunds more than paid" true (result > paid)
          | calls ->
              Alcotest.failf "expected one refund call, got %s"
                (String.concat "; " (List.map string_of_call calls)))
      | [] -> Alcotest.fail "empty path")
  | None -> Alcotest.failf "expected a path:\n%s" (format_finding f)

(* --- Preconditions --- *)

(* A requires stricter than what the rule guarantees: Settle after the
   whole period is used calls refund with used_days == period_days *)
let test_precondition_violated () =
  let r = lint (variant "used_days <= period_days\n" "used_days < period_days\n") in
  let f = the FnPrecondition r.findings in
  Alcotest.(check (list string)) "rule" [ "SUB-06" ] f.rule_ids;
  Alcotest.(check bool)
    "names the clause" true
    (Test_util.contains "used_days < period_days" f.message);
  match f.counterexample with
  | Some { steps; _ } ->
      let last = List.nth steps (List.length steps - 1) in
      Alcotest.(check string) "the call's step" "Settle" last.event
  | None -> Alcotest.failf "expected a path:\n%s" (format_finding f)

let guarded guard =
  Printf.sprintf
    {|
domain Split {
  entity Split { total: Int, parts: Int, share: Int }
  states { Open, Done }
  initial Open where total >= 0 and parts >= 0 and share == 0
  terminal Done
  events { Close }
  commands { }
  pure fn portion(total: Int, parts: Int) -> Int
    requires parts > 0
    ensures 0 <= result
}

[SPL-01] When Close occurs, if status == Open and %s,
         the system shall transition to Done and set share = portion(total, parts).
[SPL-02] When Close occurs, if status == Open and not (%s),
         the system shall reject with "nothing to split".
|}
    guard guard

(* The right operand of [and] is evaluated only when the left one holds *)
let test_precondition_short_circuit () =
  none FnPrecondition (lint (guarded "parts > 0 and portion(total, parts) > 0")).findings;
  (* both guards make the call first *)
  Alcotest.(check (list (list string)))
    "rules" [ [ "SPL-01" ]; [ "SPL-02" ] ]
    (List.map
       (fun f -> f.rule_ids)
       (of_kind FnPrecondition (lint (guarded "portion(total, parts) > 0 and parts > 0")).findings))

let test_precondition_in_invariant () =
  let src =
    variant "// Never refund more"
      "[SUB-07] Every Subscription shall have refund(paid, used_days, period_days - 1) <= paid.\n\
       // Never refund more"
  in
  (* one finding per clause the call can break, each with its path *)
  Alcotest.(check (list string))
    "clauses"
    [ "period_days > 0"; "used_days <= period_days" ]
    (List.map
       (fun f ->
         Alcotest.(check (list string)) "rule" [ "SUB-07" ] f.rule_ids;
         Alcotest.(check bool) "path" true (Option.is_some f.counterexample);
         List.find
           (fun c -> Test_util.contains ("`" ^ c ^ "`") f.message)
           [ "period_days > 0"; "used_days <= period_days" ])
       (of_kind FnPrecondition (lint src).findings))

(* --- Contracts that cannot be met --- *)

let test_unrealizable_contract () =
  let r =
    lint
      (variant requires "requires period_days > 0 and 0 <= used_days and used_days <= period_days")
  in
  let f = the UnrealizableContract r.findings in
  Alcotest.(check (option int)) "line" (Some 17) f.line;
  match f.witness with
  | Some w -> (
      match List.assoc_opt "paid" w with
      | Some (Int paid) -> Alcotest.(check bool) "a negative paid" true (paid < 0)
      | Some _ | None -> Alcotest.failf "expected paid in the witness: %s" (string_of_witness w))
  | None -> Alcotest.fail "expected a witness"

let test_realizable_contracts () = none UnrealizableContract (lint subscription).findings

(* --- CLI --- *)

let test_cli_assumptions () =
  let code, out, err = Test_util.run [ "lint"; subscription_file ] in
  Alcotest.(check int) ("exit status " ^ err) 0 code;
  Alcotest.(check bool)
    out true
    (Test_util.contains "SUB-01 assuming refund's contract" (out ^ err));
  let code, out, _ = Test_util.run [ "lint"; "--format"; "json"; subscription_file ] in
  Alcotest.(check int) "json exit status" 0 code;
  let doc = Yojson.Safe.from_string out in
  let open Yojson.Safe.Util in
  let sub01 =
    List.find (fun e -> e |> member "rule" = `String "SUB-01") (doc |> member "evidence" |> to_list)
  in
  Alcotest.(check (list string))
    "assumes" [ "refund" ]
    (sub01 |> member "assumes" |> to_list |> List.map to_string)

let test_review_trust_points () =
  let code, out, err = Test_util.run [ "doc"; "--as"; "review"; subscription_file ] in
  Alcotest.(check int) ("exit status " ^ err) 0 code;
  List.iter
    (fun sub ->
      if not (Test_util.contains sub out) then Alcotest.failf "expected %S in:\n%s" sub out)
    [
      "## Pure functions (trust points)";
      "- **refund(paid: Int, used_days: Int, period_days: Int) -> Int**";
      "  - relied on by SUB-01";
      "proved for all reachable states, assuming refund's contract";
    ]

(* --- Trust-point FMEA --- *)

(* SUB-07 depends on the contract (a forbidden emission assumes every
   contract a transition relies on), but no broken refund can make it fail *)
let with_forbid =
  subscription ^ "\n[SUB-07] While in Active, a Subscription shall not emit PayOut.\n"

let impacts ?(violated = []) src =
  match Lint.Fmea.analyze ~violated (parse_string src) with
  | [ { fn = "refund"; impacts } ] -> impacts
  | rows -> Alcotest.failf "expected one row, for refund; got %d" (List.length rows)

let impact id impacts =
  match List.assoc_opt id impacts with Some i -> i | None -> Alcotest.failf "no impact for %s" id

let test_fmea_breaks_dependent () =
  match impact "SUB-01" (impacts subscription) with
  | Breaks { path; _ } -> (
      let final = match List.rev path.steps with s :: _ -> s.state | [] -> path.initial in
      match (List.assoc_opt "refunded" final, List.assoc_opt "paid" final) with
      | Some (Int refunded), Some (Int paid) ->
          (* the witness really violates SUB-01 *)
          Alcotest.(check bool) "refunded outside [0, paid]" true (refunded < 0 || refunded > paid)
      | _ -> Alcotest.fail "the final state reads no refunded and paid")
  | Holds_proved | Holds_bounded _ | Independent | Already_violated ->
      Alcotest.fail "SUB-01 should break when refund's ensures is dropped"

let test_fmea_independent_holds () =
  let impacts = impacts with_forbid in
  (match impact "SUB-02" impacts with
  | Independent -> ()
  | Breaks _ | Holds_proved | Holds_bounded _ | Already_violated ->
      Alcotest.fail "SUB-02 reads nothing refund's result flows into");
  (* re-checked without the contract, and still holds *)
  (match impact "SUB-07" impacts with
  | Holds_proved | Holds_bounded _ -> ()
  | Breaks _ | Independent | Already_violated ->
      Alcotest.fail "SUB-07 should be re-checked and hold");
  Alcotest.(check (list string))
    "only SUB-01 breaks" [ "SUB-01" ]
    (List.filter_map (fun (id, i) -> if Lint.Fmea.breaks i then Some id else None) impacts)

let test_fmea_already_violated () =
  match impact "SUB-01" (impacts ~violated:[ "SUB-01" ] subscription) with
  | Already_violated -> ()
  | Breaks _ | Holds_proved | Holds_bounded _ | Independent ->
      Alcotest.fail "a rule lint finds violated is not blamed on the contract"

let test_fmea_needs_ensures () =
  let src = variant ensures "" in
  Alcotest.(check int)
    "no row without an ensures" 0
    (List.length (Lint.Fmea.analyze ~violated:[] (parse_string src)))

let test_review_impact_table () =
  let spec = parse_string with_forbid in
  let { Lint.Z3_check.findings; evidence } = Lint.Z3_check.lint spec in
  let review =
    Reports.Review.build ~depth:Smt.Bmc.default_depth ~source:with_forbid ~findings ~evidence spec
  in
  let md = Reports.Review.to_markdown review in
  List.iter
    (fun sub -> if not (Test_util.contains sub md) then Alcotest.failf "expected %S in:\n%s" sub md)
    [
      "## Trust-point impact";
      "| Contract violated | Breaks | Holds independently |";
      "| --- | --- | --- |";
      "| `refund` | **SUB-01** | SUB-02, SUB-07 (proved) |";
      "- `refund` breaks **SUB-01**: `Active → Cancel [SUB-05] → Cancelled → Settle [SUB-06] → \
       Closed`";
    ];
  (* after the functions it is about, before the rules *)
  let index sub =
    match Str.search_forward (Str.regexp_string sub) md 0 with i -> i | exception Not_found -> -1
  in
  Alcotest.(check bool)
    "section order" true
    (index "## Pure functions" < index "## Trust-point impact"
    && index "## Trust-point impact" < index "## Rules");
  let open Yojson.Safe.Util in
  let json = Reports.Review.to_json ~file:"subscription.orthos" review in
  match json |> member "trust_points" |> to_list with
  | [ row ] ->
      Alcotest.(check string) "function" "refund" (row |> member "function" |> to_string);
      let of_rule id =
        List.find (fun r -> r |> member "rule" = `String id) (row |> member "rules" |> to_list)
      in
      Alcotest.(check string) "SUB-01" "breaks" (of_rule "SUB-01" |> member "impact" |> to_string);
      Alcotest.(check bool) "SUB-01 path" true (of_rule "SUB-01" |> member "counterexample" <> `Null);
      Alcotest.(check string)
        "SUB-02" "independent"
        (of_rule "SUB-02" |> member "impact" |> to_string);
      Alcotest.(check string) "SUB-07" "holds" (of_rule "SUB-07" |> member "impact" |> to_string)
  | rows -> Alcotest.failf "expected one trust point, got %d" (List.length rows)

let test_review_cli_impact_table () =
  let code, out, err = Test_util.run [ "doc"; "--as"; "review"; subscription_file ] in
  Alcotest.(check int) ("exit status " ^ err) 0 code;
  if not (Test_util.contains "| `refund` | **SUB-01** | SUB-02 |" out) then
    Alcotest.failf "expected the impact table in:\n%s" out

(* --- Trace replay --- *)

let int n = Printf.sprintf {|{ "#bigint": "%d" }|} n

let itf_state ~status ~used ~refunded ~emitted ?(calls = []) () =
  Printf.sprintf
    {|{ "current": { "status": { "tag": "%s" }, "paid": %s, "period_days": %s, "used_days": %s, "refunded": %s },
        "lastEmitted": { "#set": [%s] }, "calls": [%s] }|}
    status (int 3000) (int 30) (int used) (int refunded)
    (String.concat ", " (List.map (Printf.sprintf {|{ "tag": "%s" }|}) emitted))
    (String.concat ", "
       (List.map
          (fun (args, result) ->
            Printf.sprintf {|{ "fn": "refund", "args": [%s], "result": %s }|}
              (String.concat ", " (List.map int args))
              (int result))
          calls))

(* Active, a day used, cancelled, then settled with the [calls] recorded *)
let itf ?(settled = 2900) calls =
  Printf.sprintf {|{ "vars": ["current", "lastEmitted", "calls"], "states": [%s] }|}
    (String.concat ",\n"
       [
         itf_state ~status:"Active" ~used:0 ~refunded:0 ~emitted:[] ();
         itf_state ~status:"Active" ~used:1 ~refunded:0 ~emitted:[] ();
         itf_state ~status:"Cancelled" ~used:1 ~refunded:0 ~emitted:[] ();
         itf_state ~status:"Closed" ~used:1 ~refunded:settled ~emitted:[ "PersistState"; "PayOut" ]
           ~calls ();
       ])

let verify json = Traces.Trace.verify_trace (parse_string subscription) json

let violations json =
  match verify json with Ok _ -> Alcotest.fail "expected violations" | Error vs -> vs

let test_trace_ok () =
  match verify (itf [ ([ 3000; 1; 30 ], 2900) ]) with
  | Ok summary -> Alcotest.(check int) "transitions" 3 summary.transitions_checked
  | Error vs ->
      Alcotest.failf "unexpected:\n%s"
        (String.concat "\n" (List.map Traces.Trace.string_of_violation vs))

let test_trace_ensures () =
  match violations (itf ~settled:3001 [ ([ 3000; 1; 30 ], 3001) ]) with
  | Traces.Trace.ContractViolation { call; broken = Ensures clause; _ } :: _ ->
      Alcotest.(check string) "fn" "refund" call.fn;
      Alcotest.(check string) "clause" "result <= paid" (string_of_expr clause)
  | vs ->
      Alcotest.failf "expected an ensures violation:\n%s"
        (String.concat "\n" (List.map Traces.Trace.string_of_violation vs))

let test_trace_requires () =
  let vs = violations (itf [ ([ 3000; 1; 30 ], 2900); ([ 3000; 40; 30 ], 0) ]) in
  if
    not
      (List.exists
         (function
           | Traces.Trace.ContractViolation { broken = Requires clause; _ } ->
               string_of_expr clause = "used_days <= period_days"
           | _ -> false)
         vs)
  then
    Alcotest.failf "expected a requires violation:\n%s"
      (String.concat "\n" (List.map Traces.Trace.string_of_violation vs))

let test_trace_impure () =
  let vs = violations (itf [ ([ 3000; 1; 30 ], 2900); ([ 3000; 1; 30 ], 2800) ]) in
  if
    not
      (List.exists
         (function Traces.Trace.ContractViolation { broken = Impure _; _ } -> true | _ -> false)
         vs)
  then
    Alcotest.failf "expected an impure call:\n%s"
      (String.concat "\n" (List.map Traces.Trace.string_of_violation vs))

let test_trace_missing_call () =
  let vs = violations (itf []) in
  if
    not
      (List.exists
         (function Traces.Trace.EvalError { error = MissingCall _; _ } -> true | _ -> false)
         vs)
  then
    Alcotest.failf "expected a missing call:\n%s"
      (String.concat "\n" (List.map Traces.Trace.string_of_violation vs))

(* --- Diff --- *)

let diff old_src new_src =
  Diff.compare ~depth:Smt.Bmc.default_depth ~proof_timeout_ms:Smt.Chc.default_timeout_ms
    ~proof_budget_ms:Lint.Z3_check.default_proof_budget_ms (parse_string old_src)
    (parse_string new_src)

let clauses (t : Diff.t) =
  List.map
    (fun (c : Diff.contract_change) ->
      (Diff.contract_clause_text c, c.weakens, List.map fst c.witness))
    t.contracts

let clause_t = Alcotest.(list (triple string bool (list string)))

let test_diff_weakened () =
  let t =
    diff subscription
      (variant
         (requires ^ "\n    " ^ ensures)
         "requires 0 <= paid and period_days > 1 and 0 <= used_days and used_days <= period_days\n\
         \    ensures 0 <= result and result <= paid + 1")
  in
  Alcotest.check clause_t "per clause"
    [
      ("refund requires `period_days > 1`", true, [ "paid"; "used_days"; "period_days" ]);
      ("refund ensures `result <= paid`", true, [ "paid"; "used_days"; "period_days"; "result" ]);
    ]
    (clauses t);
  Alcotest.(check bool) "weakens" true (Diff.weakens t);
  (* the rules make the same calls: they did not change *)
  Alcotest.(check bool)
    "rules unchanged" true
    (List.for_all
       (function Diff.Rule_matched m -> Diff.unchanged m | Rule_added _ | Rule_removed _ -> false)
       t.rules)

let test_diff_strengthened () =
  let t = diff subscription (variant ensures (ensures ^ " and result <= paid + 0")) in
  Alcotest.check clause_t "an equivalent clause is no change" [] (clauses t);
  let t =
    diff subscription (variant requires "requires 0 <= paid and period_days > 0 and 0 <= used_days")
  in
  Alcotest.check clause_t "a weaker requires asks more of implementations"
    [
      ("refund requires `used_days <= period_days`", false, [ "paid"; "used_days"; "period_days" ]);
    ]
    (clauses t);
  Alcotest.(check bool) "does not weaken" false (Diff.weakens t)

let test_diff_report () =
  let old_file = Test_util.temp_spec subscription in
  let new_file = Test_util.temp_spec (variant ensures "ensures 0 <= result") in
  let code, out, _ = Test_util.run [ "diff"; old_file; new_file ] in
  Alcotest.(check int) "exit status" 1 code;
  List.iter
    (fun sub ->
      if not (Test_util.contains sub out) then Alcotest.failf "expected %S in:\n%s" sub out)
    [ "## Contracts"; "**this change WEAKENS refund**: no longer ensures `result <= paid`" ];
  let code, out, _ = Test_util.run [ "diff"; "--format"; "json"; old_file; new_file ] in
  Alcotest.(check int) "json exit status" 1 code;
  let open Yojson.Safe.Util in
  match Yojson.Safe.from_string out |> member "contracts" |> to_list with
  | [ c ] ->
      Alcotest.(check string) "kind" "ensures" (c |> member "kind" |> to_string);
      Alcotest.(check bool) "weakens" true (c |> member "weakens" |> to_bool)
  | cs -> Alcotest.failf "expected one contract change, got %d" (List.length cs)

(* --- The canonical form --- *)

let test_spec_hash () =
  let h src = Ears.Spec_hash.hash (parse_string src) in
  Alcotest.(check bool)
    "a contract change changes the hash" false
    (h subscription = h (variant ensures "ensures 0 <= result"))

(* --- Z3 boundary vector synthesis & TS contract test generation --- *)

let test_fn_vectors_subscription () =
  let spec = parse_string subscription in
  let f = List.hd spec.fns in
  let vectors = Smt.Fn_vectors.synthesize ~enums:spec.enums f in
  Alcotest.(check bool) "synthesizes multiple vectors" true (List.length vectors >= 5);
  let as_ints = function
    | [ IntLit paid; IntLit used; IntLit period ] -> (paid, used, period)
    | _ -> Alcotest.fail "expected 3 integer literals"
  in
  let tuples = List.map as_ints vectors in
  (* Every synthesized vector must satisfy refund's requires *)
  List.iter
    (fun (paid, used, period) ->
      Alcotest.(check bool)
        (Printf.sprintf "valid requires for (%d, %d, %d)" paid used period)
        true
        (0 <= paid && period > 0 && 0 <= used && used <= period))
    tuples;
  (* Tight comparison boundaries from requires *)
  Alcotest.(check bool)
    "hits used_days == period_days boundary" true
    (List.exists (fun (_, used, period) -> used = period) tuples);
  Alcotest.(check bool)
    "hits used_days == 0 boundary" true
    (List.exists (fun (_, used, _) -> used = 0) tuples);
  Alcotest.(check bool)
    "hits paid == 0 boundary" true
    (List.exists (fun (paid, _, _) -> paid = 0) tuples)

let test_fn_vectors_tight_relational () =
  (* Blind Cartesian product over [-1,0,1,2,10,100,199,200,201,499,500,501]
     cannot satisfy a + b == 500 with a > 200 and b > 200. *)
  let src =
    {|
domain Split {
  entity Split { total: Int }
  states { Open, Done }
  initial Open where total == 0
  terminal Done
  events { Apply(a: Int, b: Int) }
  commands { Save }
  pure fn combine(a: Int, b: Int) -> Int
    requires a + b == 500 and a > 200 and b > 200
    ensures result == 500
}

[S-01] When Apply(a, b) occurs, if status == Open and a + b == 500 and a > 200 and b > 200,
       the system shall transition to Done and set total = combine(a, b).
|}
  in
  let spec = parse_string src in
  let f = List.hd spec.fns in
  let vectors = Smt.Fn_vectors.synthesize ~enums:spec.enums f in
  Alcotest.(check bool) "synthesizes vectors for tight relational requires" true (vectors <> []);
  List.iter
    (function
      | [ IntLit a; IntLit b ] ->
          Alcotest.(check bool)
            "a + b == 500 and a > 200 and b > 200" true
            (a + b = 500 && a > 200 && b > 200)
      | _ -> Alcotest.fail "expected 2 integer literals")
    vectors;
  let model = Model.Ir.of_spec spec in
  let combined = Codegen.Fn_samples.for_fn model f in
  Alcotest.(check bool)
    "Fn_samples places Z3 vectors first" true
    (List.hd combined = List.hd vectors)

let test_fn_vectors_enum_and_bool () =
  let src =
    {|
domain Tiered {
  enum Tier { Free, Pro, Enterprise }
  entity Account { score: Int }
  states { Open, Closed }
  initial Open where score == 0
  terminal Closed
  events { Score(t: Tier, active: Bool) }
  commands { Save }
  pure fn weight(t: Tier, active: Bool) -> Int
    requires true
    ensures result >= 0
}

[T-01] When Score(t, active) occurs, if status == Open,
       the system shall transition to Closed and set score = weight(t, active).
|}
  in
  let spec = parse_string src in
  let f = List.hd spec.fns in
  let vectors = Smt.Fn_vectors.synthesize ~enums:spec.enums f in
  let has_tier name =
    List.exists (function [ EnumLit ("Tier", v); _ ] -> v = name | _ -> false) vectors
  in
  let has_bool b = List.exists (function [ _; BoolLit v ] -> v = b | _ -> false) vectors in
  Alcotest.(check bool) "covers Free" true (has_tier "Free");
  Alcotest.(check bool) "covers Pro" true (has_tier "Pro");
  Alcotest.(check bool) "covers Enterprise" true (has_tier "Enterprise");
  Alcotest.(check bool) "covers false" true (has_bool false);
  Alcotest.(check bool) "covers true" true (has_bool true)

let test_fn_vectors_unsat () =
  let f =
    {
      fn_name = "impossible";
      fn_params = [ ("x", TInt) ];
      fn_result = TInt;
      fn_requires = [ BinOp (Gt, Var "x", IntLit 0); BinOp (Lt, Var "x", IntLit 0) ];
      fn_ensures = [ BinOp (Gte, Var result_name, IntLit 0) ];
      fn_line = 1;
    }
  in
  Alcotest.(check int)
    "unsat requires yields empty list" 0
    (List.length (Smt.Fn_vectors.synthesize ~enums:[] f))

let test_prop_ts_verify_functions () =
  let spec = parse_string subscription in
  let prop = Codegen.Prop_ts.generate ~core_module:"./subscription.ts" (Model.Ir.of_spec spec) in
  Alcotest.(check bool)
    "emits verifyFunctions" true
    (Test_util.contains "export function verifyFunctions(" prop);
  Alcotest.(check bool) "imports refundSamples" true (Test_util.contains "refundSamples" prop);
  Alcotest.(check bool)
    "calls verifyFunctions in runCorePropertyTests" true
    (Test_util.contains "verifyFunctions(fns);" prop)

(* --- Editor --- *)

let test_lsp_symbol () =
  match Langserver.Symbols.find (Langserver.Symbols.of_text subscription) "refund" with
  | [ s ] ->
      Alcotest.(check string) "kind" "pure function" (Langserver.Symbols.kind_label s.kind);
      Alcotest.(check bool)
        "the declaration shows the contract" true
        (Test_util.contains "ensures 0 <= result and result <= paid" s.decl)
  | found -> Alcotest.failf "expected one declaration of refund, got %d" (List.length found)

let () =
  Alcotest.run "orthos pure functions"
    [
      ( "declarations",
        [
          Alcotest.test_case "parse" `Quick test_parse;
          Alcotest.test_case "type errors" `Quick test_type_errors;
          Alcotest.test_case "unused" `Quick test_unused_fn;
          Alcotest.test_case "spec hash" `Quick test_spec_hash;
          Alcotest.test_case "editor symbol" `Quick test_lsp_symbol;
        ] );
      ( "lint",
        [
          Alcotest.test_case "proof assumes the contract" `Quick test_proof_assumes_contract;
          Alcotest.test_case "mutation breaks the proof" `Quick test_mutation_breaks_proof;
          Alcotest.test_case "precondition violated" `Quick test_precondition_violated;
          Alcotest.test_case "precondition short-circuit" `Quick test_precondition_short_circuit;
          Alcotest.test_case "precondition in invariant" `Quick test_precondition_in_invariant;
          Alcotest.test_case "unrealizable contract" `Quick test_unrealizable_contract;
          Alcotest.test_case "realizable contracts" `Quick test_realizable_contracts;
          Alcotest.test_case "CLI assumptions" `Quick test_cli_assumptions;
          Alcotest.test_case "review trust points" `Quick test_review_trust_points;
        ] );
      ( "trust-point FMEA",
        [
          Alcotest.test_case "dependent rule breaks" `Quick test_fmea_breaks_dependent;
          Alcotest.test_case "independent rules hold" `Quick test_fmea_independent_holds;
          Alcotest.test_case "already violated" `Quick test_fmea_already_violated;
          Alcotest.test_case "needs an ensures" `Quick test_fmea_needs_ensures;
          Alcotest.test_case "review table" `Quick test_review_impact_table;
          Alcotest.test_case "review command" `Quick test_review_cli_impact_table;
        ] );
      ( "trace",
        [
          Alcotest.test_case "recorded calls" `Quick test_trace_ok;
          Alcotest.test_case "ensures broken" `Quick test_trace_ensures;
          Alcotest.test_case "requires broken" `Quick test_trace_requires;
          Alcotest.test_case "impure" `Quick test_trace_impure;
          Alcotest.test_case "missing call" `Quick test_trace_missing_call;
        ] );
      ( "diff",
        [
          Alcotest.test_case "weakened" `Quick test_diff_weakened;
          Alcotest.test_case "strengthened" `Quick test_diff_strengthened;
          Alcotest.test_case "report" `Quick test_diff_report;
        ] );
      ( "vectors",
        [
          Alcotest.test_case "subscription boundaries" `Quick test_fn_vectors_subscription;
          Alcotest.test_case "tight relational requires" `Quick test_fn_vectors_tight_relational;
          Alcotest.test_case "enum and bool coverage" `Quick test_fn_vectors_enum_and_bool;
          Alcotest.test_case "unsat requires" `Quick test_fn_vectors_unsat;
          Alcotest.test_case "prop_ts verifyFunctions" `Quick test_prop_ts_verify_functions;
        ] );
    ]
