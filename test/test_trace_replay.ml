open Test_util

let test_trace_valid () =
  let spec = parse_string escrow_spec_src in
  let trace =
    {|
{
  "vars": ["current", "lastEmitted"],
  "states": [
    {
      "#meta": { "index": 0 },
      "current": { "status": { "tag": "Created" }, "amount": { "#bigint": "500" }, "fee": { "#bigint": "10" }, "kyc_verified": true, "dispute_open": false },
      "lastEmitted": { "#set": [] }
    },
    {
      "#meta": { "index": 1 },
      "current": { "status": { "tag": "Funded" }, "amount": { "#bigint": "500" }, "fee": { "#bigint": "10" }, "kyc_verified": true, "dispute_open": false },
      "lastEmitted": { "#set": [ { "tag": "ReserveFunds" }, { "tag": "PersistState" }, { "tag": "EmitAuditLog" } ] }
    },
    {
      "#meta": { "index": 2 },
      "current": { "status": { "tag": "Released" }, "amount": { "#bigint": "500" }, "fee": { "#bigint": "10" }, "kyc_verified": true, "dispute_open": false },
      "lastEmitted": { "#set": [ { "tag": "TransferToSeller" }, { "tag": "PersistState" }, { "tag": "EmitAuditLog" } ] }
    }
  ]
}
|}
  in
  match Traces.Trace.verify_trace spec trace with
  | Ok { states_checked; transitions_checked } ->
      Alcotest.(check int) "states" 3 states_checked;
      Alcotest.(check int) "transitions" 2 transitions_checked
  | Error vs ->
      Alcotest.failf "Expected valid trace, got: %s"
        (String.concat "; " (List.map Traces.Trace.string_of_violation vs))

let test_trace_int_out_of_range () =
  let spec = parse_string escrow_spec_src in
  let trace =
    {|
{
  "states": [
    {
      "#meta": { "index": 0 },
      "current": { "status": { "tag": "Created" }, "amount": { "#bigint": "99999999999999999999" }, "fee": { "#bigint": "10" }, "kyc_verified": true, "dispute_open": false },
      "lastEmitted": { "#set": [] }
    }
  ]
}
|}
  in
  match Traces.Trace.verify_trace spec trace with
  | Error [ ParseError msg ] ->
      Alcotest.(check bool) "mentions range" true (contains_substring ~sub:"63-bit" msg)
  | _ -> Alcotest.fail "Expected an out-of-range Int parse error"

let test_trace_invariant_violation () =
  let spec = parse_string escrow_spec_src in
  let trace =
    {|
{
  "states": [
    {
      "#meta": { "index": 0 },
      "current": { "status": "Created", "amount": 50, "fee": 10, "kyc_verified": true, "dispute_open": false },
      "lastEmitted": []
    }
  ]
}
|}
  in
  match Traces.Trace.verify_trace spec trace with
  | Error [ Traces.Trace.InvariantViolation { state_index = 0; rule_id = "ESC-01" } ] -> ()
  | _ -> Alcotest.fail "Expected InvariantViolation for ESC-01"

let test_trace_illegal_transition_and_forbidden_emit () =
  let spec = parse_string escrow_spec_src in
  let trace =
    {|
{
  "states": [
    {
      "#meta": { "index": 0 },
      "current": { "status": "Created", "amount": 500, "fee": 10, "kyc_verified": true, "dispute_open": false },
      "lastEmitted": []
    },
    {
      "#meta": { "index": 1 },
      "current": { "status": "Released", "amount": 500, "fee": 10, "kyc_verified": true, "dispute_open": false },
      "lastEmitted": [ "TransferToSeller", "PersistState", "EmitAuditLog" ]
    }
  ]
}
|}
  in
  match Traces.Trace.verify_trace spec trace with
  | Error vs ->
      let has_forbid =
        List.exists
          (function
            | Traces.Trace.ForbiddenEmission { rule_id = "ESC-07"; command = "TransferToSeller"; _ }
              ->
                true
            | _ -> false)
          vs
      in
      let has_illegal =
        List.exists
          (function
            | Traces.Trace.IllegalTransition { from_state = "Created"; to_state = "Released"; _ } ->
                true
            | _ -> false)
          vs
      in
      Alcotest.(check bool) "caught forbidden emit" true has_forbid;
      Alcotest.(check bool) "caught illegal transition" true has_illegal
  | Ok _ -> Alcotest.fail "Expected violations for Created -> Released jump"

let counter_spec =
  parse_string
    {|
domain Counter {
  entity Counter { n: Int }
  states { Open }
  initial Open
  events { Bump }
  commands { }
}

[C-01] Every Counter shall have n - 1 < n.
[C-02] When Bump occurs, if status == Open,
       the system shall stay in Open and set n = n + 1.
|}

let show_violations vs = List.map Traces.Trace.string_of_violation vs |> String.concat "; "

let test_trace_overflow_is_a_violation () =
  (* min_int - 1 overflows in the invariant *)
  (match Traces.Trace.verify_trace counter_spec (counter_trace [ min_int ]) with
  | Error [ EvalError { state_index = 0; rule_id = "C-01"; error = IntOverflow _ } ] -> ()
  | Error vs -> Alcotest.failf "unexpected violations: %s" (show_violations vs)
  | Ok _ -> Alcotest.fail "expected an overflow in C-01");
  (* max_int + 1 in the step's update: the step cannot be judged, so it is
     not also reported as an illegal transition *)
  match Traces.Trace.verify_trace counter_spec (counter_trace [ max_int; 0 ]) with
  | Error [ (EvalError { state_index = 0; rule_id = "C-02"; error = IntOverflow _ } as v) ] ->
      Alcotest.(check string)
        "message"
        (Printf.sprintf
           "State #0: cannot evaluate [C-02]: `n + 1` overflows: %d and 1 leave the 63-bit Int \
            range replay supports"
           max_int)
        (Traces.Trace.string_of_violation v)
  | Error vs -> Alcotest.failf "unexpected violations: %s" (show_violations vs)
  | Ok _ -> Alcotest.fail "expected an overflow in C-02"

let test_trace_overflow_spares_good_steps () =
  match Traces.Trace.verify_trace counter_spec (counter_trace [ 1; 2; 2 ]) with
  | Ok { states_checked = 3; transitions_checked = 2 } -> ()
  | Ok _ -> Alcotest.fail "wrong counts"
  | Error vs -> Alcotest.failf "unexpected violations: %s" (show_violations vs)

let ledger_spec =
  parse_string
    {|
domain Ledger {
  entity Ledger { balances: Map<String, Int>, limits: Map<Int, Int> }
  states { Open }
  initial Open
  events { }
  commands { }
}

[L-01] Every Ledger shall have balances["a"] >= 0.
[L-02] Every Ledger shall have ("b" in balances) and balances["b"] >= 0.
[L-03] Every Ledger shall have limits[ 1 ] > 0.
|}

let ledger_trace ~balances ~limits =
  Printf.sprintf
    {|{ "states": [ { "current": { "status": "Open", "balances": %s, "limits": %s }, "lastEmitted": [] } ] }|}
    balances limits

let test_trace_missing_key_is_a_violation () =
  (* L-02 guards its read with `in`: and short-circuits, so the missing "b"
     violates it rather than failing to evaluate *)
  match Traces.Trace.verify_trace ledger_spec (ledger_trace ~balances:"{}" ~limits:"{}") with
  | Error
      [
        (EvalError { rule_id = "L-01"; error = MissingKey { key = VString "a"; _ }; _ } as v);
        InvariantViolation { state_index = 0; rule_id = "L-02" };
        EvalError { rule_id = "L-03"; error = MissingKey { key = VInt 1; _ }; _ };
      ] ->
      Alcotest.(check string)
        "message"
        {|State #0: cannot evaluate [L-01]: `balances["a"]` reads key "a", which the trace's map does not hold|}
        (Traces.Trace.string_of_violation v)
  | Error vs -> Alcotest.failf "unexpected violations: %s" (show_violations vs)
  | Ok _ -> Alcotest.fail "expected missing keys"

let test_trace_int_map_keys () =
  let spec =
    parse_string
      {|
domain Limits {
  entity Limits { limits: Map<Int, Int> }
  states { Open }
  initial Open
  events { Grow }
  commands { }
}

[M-01] When Grow occurs, if status == Open,
       the system shall stay in Open and set limits = put(limits, 1, 5).
|}
  in
  let state limits =
    Printf.sprintf {|{ "current": { "status": "Open", "limits": %s }, "lastEmitted": [] }|} limits
  in
  let trace = Printf.sprintf {|{ "states": [ %s, %s ] }|} (state "{}") (state {|{ "1": 5 }|}) in
  match Traces.Trace.verify_trace spec trace with
  | Ok { transitions_checked = 1; _ } -> ()
  | Ok _ -> Alcotest.fail "wrong counts"
  | Error vs -> Alcotest.failf "unexpected violations: %s" (show_violations vs)

let test_trace_bad_values_are_parse_errors () =
  let parse_error spec trace =
    match Traces.Trace.verify_trace spec trace with
    | Error [ ParseError msg ] -> msg
    | Error vs -> Alcotest.failf "unexpected violations: %s" (show_violations vs)
    | Ok _ -> Alcotest.fail "expected a parse error"
  in
  Alcotest.(check string)
    "wrong type" {|State #0 field "n": expected Int or {"#bigint": "..."}|}
    (parse_error counter_spec {|{ "states": [ { "current": { "status": "Open", "n": "ten" } } ] }|});
  Alcotest.(check bool)
    "missing field" true
    (contains_substring ~sub:{|field "n"|}
       (parse_error counter_spec {|{ "states": [ { "current": { "status": "Open" } } ] }|}));
  Alcotest.(check bool)
    "map key" true
    (contains_substring ~sub:{|map key "one" is not a valid Int|}
       (parse_error ledger_spec
          (ledger_trace ~balances:{|{ "a": 1, "b": 1 }|} ~limits:{|{ "one": 5 }|})))

let test_trace_sub_machine_status () =
  let spec =
    parse_string
      {|
import "./sub.orthos" as Sub

domain Parent {
  entity Parent { subs: Map<String, Sub> }
  states { Ready }
  initial Ready
  events { Add, Start }
  commands { }
}

[R-0] When Add occurs, if not ("x" in subs),
      the system shall stay in Ready
      and set subs = set_status(subs, "x", Sub::Idle).
[R-1] When Start occurs,
      if subs["x"]->status == Sub::Idle,
      the system shall stay in Ready
      and set subs = set_status(subs, "x", Sub::Running).
|}
  in
  let state subs =
    Printf.sprintf {|{ "current": { "status": "Ready", "subs": %s }, "lastEmitted": [] }|} subs
  in
  let trace =
    Printf.sprintf {|{ "states": [ %s, %s, %s ] }|} (state "{}") (state {|{ "x": "Idle" }|})
      (state {|{ "x": { "tag": "Running" } }|})
  in
  match Traces.Trace.verify_trace spec trace with
  | Ok { transitions_checked = 2; _ } -> ()
  | Ok _ -> Alcotest.fail "wrong counts"
  | Error vs -> Alcotest.failf "unexpected violations: %s" (show_violations vs)

let () =
  Alcotest.run "orthos trace_replay"
    [
      ( "trace",
        [
          Alcotest.test_case "valid Escrow ITF trace" `Quick test_trace_valid;
          Alcotest.test_case "out-of-range Int rejected" `Quick test_trace_int_out_of_range;
          Alcotest.test_case "invariant violation" `Quick test_trace_invariant_violation;
          Alcotest.test_case "illegal transition & forbidden emit" `Quick
            test_trace_illegal_transition_and_forbidden_emit;
          Alcotest.test_case "Int overflow is a violation" `Quick test_trace_overflow_is_a_violation;
          Alcotest.test_case "overflow-free steps replay" `Quick
            test_trace_overflow_spares_good_steps;
          Alcotest.test_case "missing map key is a violation" `Quick
            test_trace_missing_key_is_a_violation;
          Alcotest.test_case "Int map keys" `Quick test_trace_int_map_keys;
          Alcotest.test_case "ill-typed values are parse errors" `Quick
            test_trace_bad_values_are_parse_errors;
          Alcotest.test_case "sub-machine statuses" `Quick test_trace_sub_machine_status;
        ] );
    ]
