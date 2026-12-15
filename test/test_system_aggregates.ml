(* Invariants that compare a count or a sum with anything (SYS-01 step 7,
   tier 2), and rules that step a member together with its parent: proved
   for any number of members through accumulators and anonymous siblings,
   violated with a path of real members, or open when only the members the
   proof does not track break them. On examples/refunds. *)

open Ears.Finding
open System_fixtures

let example = "../examples/refunds"
let files = [ "payment.orthos"; "refund.orthos"; "refunds.system" ]

(* A copy of the example, with [edit] applied to each file *)
let refunds ?(edit = fun _ text -> text) () =
  let dir = directory (List.map (fun f -> (f, edit f (read (Filename.concat example f)))) files) in
  Filename.concat dir "refunds.system"

let replace ~sub ~by text =
  let i = Test_util.index_of sub text in
  let rest = i + String.length sub in
  String.sub text 0 i ^ by ^ String.sub text rest (String.length text - rest)

let in_system edit =
  refunds ~edit:(fun f text -> if f = "refunds.system" then edit text else text) ()

let append more = in_system (fun text -> text ^ more)

let proved id r =
  match level_of id r with
  | Proved _ -> ()
  | Bounded _ | Violated -> Alcotest.failf "%s not proved:\n%s" id (show r.System.Lint.findings)

let test_proved () =
  let findings, r = lint (refunds ()) in
  expect_clean findings;
  List.iter (fun id -> proved id r) [ "PS-90"; "PS-91"; "PS-92"; "PS-93"; "refunds.payment" ];
  Alcotest.(check (list string)) "no finding" [] (List.map format_finding r.findings)

(* The payment's totals count one more than the refund: a real path, with
   one payment and one refund *)
let wrong_total =
  in_system
    (replace ~sub:"step payments[p] with Refunded(amount)."
       ~by:"step payments[p] with Refunded(amount + 1).")

let test_violated () =
  let _, r = lint wrong_total in
  let f = violation "PS-90" r in
  Alcotest.(check bool)
    "about a payment and its children" true
    (Test_util.contains "a member of payments and its children" f.message);
  Alcotest.(check bool)
    "real members" true
    (Test_util.contains "1 member of payments and 1 member of refunds" f.message);
  Alcotest.(check bool)
    "the refund is issued" true
    (List.exists (fun o -> Test_util.contains "IssueRefund -> PS-20" o) (path_of f))

(* A refund's own adjustment: the totals break for real; a sum that stays
   non-negative breaks only with a refund the proof does not track, and no
   path with up to 3 real refunds breaks it, so it is open *)
let with_adjustments =
  refunds
    ~edit:(fun f text ->
      match f with
      | "refund.orthos" ->
          replace ~sub:"  terminal Issued\n" ~by:""
            (replace ~sub:"events { Issue(p: String, a: Int) }"
               ~by:"events { Issue(p: String, a: Int), Adjust(d: Int) }" text)
          ^ {|
[R-12] When Adjust(d) occurs, if status == Issued and amount + d >= 0,
       the system shall stay and set amount = amount + d.
[R-13] When Adjust(d) occurs, if status == New or amount + d < 0,
       the system shall reject with "no such adjustment".
|}
      | "refunds.system" ->
          text ^ "\n[PS-94] Every p in payments shall have sum(r in refunds on p, r.amount) >= 0.\n"
      | _ -> text)
    ()

let test_confirmation () =
  let _, r = lint with_adjustments in
  ignore (violation "PS-90" r);
  (match level_of "PS-94" r with
  | Bounded _ -> ()
  | Proved _ | Violated -> Alcotest.failf "PS-94 should be open:\n%s" (show r.findings));
  match List.find_opt (fun f -> f.rule_ids = [ "PS-94" ]) r.findings with
  | Some f ->
      Alcotest.(check bool) "a note" true (f.severity = Note);
      Alcotest.(check bool)
        "says why" true
        (Test_util.contains "none with up to 3 real members of refunds" f.message)
  | None -> Alcotest.fail "no finding for PS-94"

let test_check_errors () =
  let errors_of system =
    match checked system with
    | Some _, _ -> Alcotest.failf "expected errors"
    | None, findings -> List.map (fun f -> f.message) (errors findings)
  in
  let expect ~sub system =
    let messages = errors_of system in
    if not (List.exists (Test_util.contains sub) messages) then
      Alcotest.failf "expected %S, got:\n%s" sub (String.concat "\n" messages)
  in
  expect ~sub:"reads only the counted member"
    (append
       "\n\
        [PS-80] Every p in payments shall have sum(r in refunds on p, \
        payments[r.payment].captured) >= 0.\n");
  expect ~sub:"is an aggregate, which only an invariant reads"
    (append
       "\n\
        [PS-81] Every p in payments shall have sum(r in refunds on p, count(s in refunds where \
        s.amount > 0)) >= 0.\n");
  expect ~sub:"is an aggregate, which only an invariant reads"
    (append
       "\n\
        [PS-22] When Pay(p) occurs, if count(r in refunds where r.amount > 0) > 3, the system \
        shall reject with \"busy\".\n");
  expect ~sub:"Every m, n in P cannot count"
    (append "\n[PS-82] Every p, q in payments shall have sum(r in refunds on p, r.amount) >= 0.\n");
  (* A broadcast that changes what a sum reads *)
  let voided =
    refunds
      ~edit:(fun f text ->
        match f with
        | "refund.orthos" ->
            replace ~sub:"events { Issue(p: String, a: Int) }"
              ~by:"events { Issue(p: String, a: Int), Void }" text
            ^ "\n[R-14] When Void occurs, the system shall stay and set amount = 0.\n"
        | "refunds.system" ->
            replace ~sub:"  IssueRefund(id: String, p: String, amount: Int)"
              ~by:"  IssueRefund(id: String, p: String, amount: Int),\n  VoidAll(p: String)" text
            ^ "\n\
               [PS-30] When VoidAll(p) occurs, if p in payments, the system shall step every r in \
               refunds on p with Void.\n"
        | _ -> text)
      ()
  in
  expect ~sub:"S7" voided;
  expect ~sub:"PS-30 steps every member of refunds with Void, which changes amount" voided

(* --- Trace replay counts and sums the recorded members --- *)

let payment ?(captured = 100) ?(refunded = 0) ?(count = 0) key =
  Printf.sprintf {|"%s": {"status": "Open", "captured": %d, "refunded": %d, "refund_count": %d}|}
    key captured refunded count

let refund ~amount key =
  Printf.sprintf {|"%s": {"status": "Issued", "payment": "p", "amount": %d}|} key amount

let state ?meta ?(refunds = []) payments =
  Printf.sprintf {|{%s"payments": {%s}, "refunds": {%s}}|}
    (match meta with Some m -> Printf.sprintf {|"#meta": %s, |} m | None -> "")
    (String.concat ", " payments) (String.concat ", " refunds)

let event name params = Printf.sprintf {|{"event": "%s", "params": %s}|} name params

let replay system states =
  match checked system with
  | Some c, _ ->
      System.Replay.verify ~system_file:system ~trace_file:"t.json" c
        (Printf.sprintf {|{"states": [%s]}|} (String.concat ",\n" states))
  | None, fs -> Alcotest.failf "the system does not check:\n%s" (show fs)

let test_replay () =
  let start =
    [
      state [];
      state ~meta:(event "Pay" {|{"p": "p"}|}) [ payment ~captured:0 "p" ];
      state ~meta:(event "Capture" {|{"p": "p", "amount": 100}|}) [ payment "p" ];
    ]
  in
  let issued totals =
    state
      ~meta:(event "IssueRefund" {|{"id": "r", "p": "p", "amount": 30}|})
      ~refunds:[ refund ~amount:30 "r" ]
      [ totals ]
  in
  (match replay (refunds ()) (start @ [ issued (payment ~refunded:30 ~count:1 "p") ]) with
  | Ok _ -> ()
  | Error ls ->
      Alcotest.failf "expected the trace to replay:\n%s"
        (show (List.map (fun (l : Ears.Report.located) -> l.finding) ls)));
  match replay wrong_total (start @ [ issued (payment ~refunded:31 ~count:1 "p") ]) with
  | Ok _ -> Alcotest.fail "expected PS-90 to break"
  | Error ls -> (
      match
        List.find_opt
          (fun f -> f.kind = TraceInvariantViolation && f.rule_ids = [ "PS-90" ])
          (List.map (fun (l : Ears.Report.located) -> l.finding) ls)
      with
      | Some f ->
          Alcotest.(check bool)
            "the sum it read" true
            (Test_util.contains "sum(r in refunds on p, r.amount) = 30" f.message)
      | None -> Alcotest.fail "no PS-90 violation")

let () =
  Alcotest.run "system aggregates"
    [
      ( "refunds",
        [
          Alcotest.test_case "proved for any number of members" `Quick test_proved;
          Alcotest.test_case "violated with real members" `Quick test_violated;
          Alcotest.test_case "a candidate no real path confirms" `Quick test_confirmation;
          Alcotest.test_case "check errors" `Quick test_check_errors;
          Alcotest.test_case "trace replay" `Quick test_replay;
        ] );
    ]
