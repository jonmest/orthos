open Ears.Ast
open Ears.Finding
open Lint.Z3_check
open Test_util

let test_tc_misspelled_field () =
  let f =
    the_type_error UnknownName (payment_with_rules "[P-1] Every Payment shall have amout > 0.\n")
  in
  Alcotest.(check (list string)) "rule ids" [ "P-1" ] f.rule_ids;
  Alcotest.(check (option int)) "line" (Some 9) f.line;
  check_message f "unknown name amout (did you mean amount?)";
  Alcotest.(check string)
    "formatted" "spec.orthos:9: error[unknown-name] P-1: unknown name amout (did you mean amount?)"
    (format_finding ~file:"spec.orthos" f)

let test_tc_misspelled_state () =
  let f =
    the_type_error UnknownName
      (payment_with_rules "[P-1] While in Pendng, Payment shall have amount > 0.\n")
  in
  check_message f "unknown state Pendng (did you mean Pending?)";
  let f =
    the_type_error UnknownName
      (payment_with_rules
         {|[P-1] When Capture(req_amount) occurs,
      if status == Bb,
      the system shall transition to Captured.
|})
  in
  (* No state is close to Bb, so there is no suggestion *)
  Alcotest.(check string) "no suggestion" "unknown name Bb" f.message;
  let f =
    the_type_error UnknownName
      (payment_with_rules
         {|[P-1] When Capture(req_amount) occurs,
      if req_amount > 0,
      the system shall transition to Captred.
|})
  in
  check_message f "unknown state Captred (did you mean Captured?)"

(* Each case is a rule block for the Payment spec, the kind of type error it
   must raise, and that error's message *)
let check_payment_errors cases =
  List.iter
    (fun (kind, rules, message) ->
      check_message (the_type_error kind (payment_with_rules rules)) message)
    cases

let test_tc_type_mismatch () =
  check_payment_errors
    [
      ( TypeMismatch,
        "[P-1] Every Payment shall have amount == \"x\".\n",
        {|cannot compare Int with String in `amount == "x"`|} );
      ( TypeMismatch,
        "[P-1] Every Payment shall have note > 0.\n",
        "operand of `>` must be Int, but `note` is String" );
      ( TypeMismatch,
        {|[P-1] When Annotate(text) occurs,
      if status == Pending,
      the system shall stay in Pending
      and set amount = text.
|},
        "field amount is Int, but `text` is String" );
    ]

let test_tc_non_bool_guard () =
  check_payment_errors
    [
      ( TypeMismatch,
        {|[P-1] When Capture(req_amount) occurs,
      if req_amount + 1,
      the system shall transition to Captured.
|},
        "guard must be Bool, but `req_amount + 1` is Int" );
      ( TypeMismatch,
        "[P-1] Every Payment shall have amount.\n",
        "invariant must be Bool, but `amount` is Int" );
    ]

let test_tc_undeclared_event () =
  let f =
    the_type_error UnknownName
      (payment_with_rules
         {|[P-1] When Captur(req_amount) occurs,
      if req_amount > 0,
      the system shall transition to Captured.
|})
  in
  check_message f "undeclared event Captur (did you mean Capture?)"

let test_tc_undeclared_command () =
  check_payment_errors
    [
      ( UnknownName,
        {|[P-1] When Capture(req_amount) occurs,
      if req_amount > 0,
      the system shall transition to Captured
      and emit PersistState, NotifySetlement(req_amount).
|},
        "undeclared command NotifySetlement (did you mean NotifySettlement?)" );
      ( UnknownName,
        "[P-1] While in Pending, a Payment shall not emit NotifySettlment.\n",
        "undeclared command NotifySettlment (did you mean NotifySettlement?)" );
    ]

let test_tc_param_mismatch () =
  check_payment_errors
    [
      ( SignatureMismatch,
        {|[P-1] When Capture(amount_req) occurs,
      if amount_req > 0,
      the system shall transition to Captured.
|},
        "rule lists Capture(amount_req) but event Capture is declared with params (req_amount)" );
      ( SignatureMismatch,
        {|[P-1] When Capture(req_amount: String) occurs,
      if req_amount != "",
      the system shall transition to Captured.
|},
        "param req_amount is declared Int in event Capture but annotated String" );
    ]

let test_tc_command_arity_and_types () =
  check_payment_errors
    [
      ( SignatureMismatch,
        {|[P-1] When Capture(req_amount) occurs,
      if req_amount > 0,
      the system shall transition to Captured
      and emit NotifySettlement.
|},
        "command NotifySettlement takes 1 argument (amount), got 0" );
      ( SignatureMismatch,
        {|[P-1] When Capture(req_amount) occurs,
      if req_amount > 0,
      the system shall transition to Captured
      and emit PersistState(amount).
|},
        "command PersistState takes 0 arguments (), got 1" );
      ( TypeMismatch,
        {|[P-1] When Annotate(text) occurs,
      if text != "",
      the system shall stay in Pending
      and emit NotifySettlement(text).
|},
        "argument amount of NotifySettlement is Int, but `text` is String" );
    ]

let test_tc_duplicate_rule_ids () =
  let f =
    the_type_error DuplicateRuleId
      (payment_with_rules
         "[P-1] Every Payment shall have amount > 0.\n[P-1] Every Payment shall have amount >= 0.\n")
  in
  Alcotest.(check (option int)) "second occurrence" (Some 10) f.line;
  check_message f "rule ID P-1 is used by 2 rules (lines 9, 10)"

let test_tc_type_names_and_imports () =
  let f =
    the_type_error UnknownType
      {|
domain Wallet {
  entity Wallet { balance: Cents }
  states { Open }
  initial Open
  events { }
  commands { }
}
|}
  in
  check_message f "unknown type Cents in field balance";
  let f =
    the_type_error UnknownType
      {|
domain Wallet {
  entity Wallet { }
  states { Open }
  initial Open
  events { Deposit(note: Strng) }
  commands { }
}
|}
  in
  check_message f "unknown type Strng in event Deposit(note) (did you mean String?)";
  let sub =
    parse_string
      {|
domain Sub {
  entity Sub { }
  states { Idle, Running }
  initial Idle
  events { }
  commands { }
}
|}
  in
  let parent rules =
    {|
import "./sub.orthos" as Sub

domain Parent {
  entity Parent { subs: Map<String, Sub> }
  states { Ready }
  initial Ready
  events { Start(id: String) }
  commands { }
}
|}
    ^ rules
  in
  let ok =
    parent
      {|[R-1] When Start(id) occurs,
      if id in subs and subs[id]->status == Sub::Idle,
      the system shall stay in Ready
      and set subs = set_status(subs, id, Sub::Running).
|}
  in
  expect_no_errors (typecheck ~imported_specs:[ ("Sub", sub) ] ok);
  let fs =
    type_errors
      ~imported_specs:[ ("Sub", sub) ]
      (parent
         {|[R-1] When Start(id) occurs,
      if subs[id]->status == Sub::Runing and subs[id]->status != Su::Idle,
      the system shall stay in Ready
      and set subs = set_status(subs, id, Idle).
|})
  in
  Alcotest.(check (list string))
    "messages"
    [
      "unknown state Sub::Runing (did you mean Running?)";
      "unknown import alias Su in Su::Idle (did you mean Sub?)";
      "unknown name Idle";
    ]
    (List.map (fun f -> f.message) fs)

let test_tc_collections_and_calls () =
  let src rules =
    {|
domain Bag {
  entity Bag { items: Set<String>, prices: Map<String, Int>, count: Int }
  states { Open }
  initial Open
  events { Put(item: String, n: Int) }
  commands { }
}
|}
    ^ rules
  in
  let messages rules = List.map (fun f -> f.message) (type_errors (src rules)) in
  Alcotest.(check (list string))
    "collection errors"
    [
      "element tested with `in` must be String, but `n` is Int";
      "`in` expects a Set or Map, but `count` is Int";
      "map key must be String, but `n` is Int";
      "unknown function ad (did you mean add?)";
      "field items is set more than once";
      "element passed to add must be String, but `n` is Int";
      "value passed to put must be Int, but `item` is String";
      "remove takes 2 arguments, got 1";
    ]
    (messages
       {|[B-1] When Put(item, n) occurs,
      if n in items and item in count and prices[n] > 0 and ad(items, item) == items,
      the system shall stay in Open
      and set items = add(items, n), prices = put(prices, item, item),
              items = remove(items).
|});
  Alcotest.(check (list string))
    "update errors"
    [
      "field items is set more than once";
      "status cannot be set directly; it is the transition target";
      "unknown field cout in update (did you mean count?)";
    ]
    (messages
       {|[B-1] When Put(item, n) occurs,
      if item != "",
      the system shall stay in Open
      and set items = add(items, item), status = Open, cout = n,
              items = add(items, item).
|})

let test_tc_declarations () =
  let messages src = List.map (fun f -> f.message) (type_errors src) in
  Alcotest.(check (list string))
    "declaration errors"
    [
      "status is the implicit state field; remove it from entity Box";
      "field size is declared twice";
      "state Open is declared twice";
      "event Shut is declared twice";
      "command Log declares msg twice";
      "unknown entity Bx (did you mean Box?)";
    ]
    (messages
       {|
domain Box {
  entity Box { status: State, size: Int, size: Int }
  states { Open, Closed, Open }
  initial Open
  events { Shut, Shut }
  commands { Log(msg: String, msg: String) }
}

[B-1] Every Bx shall have size >= 0.
|})

let test_unused_declarations () =
  let src =
    {|
domain Door {
  entity Door { opens: Int, label: String, spare: Bool }
  states { Closed, Open }
  initial Closed
  events { Open(by: String, force: Int), Close(by: String), Knock }
  commands { Log(by: String), Alarm, Unused }
}

[D-1] While in Closed, a Door shall not emit Alarm.
[D-2] When Open(by, force) occurs,
      if status == Closed and by != "",
      the system shall transition to Open
      and set opens = opens + 1
      and emit Log(by).
[D-3] When Close(by) occurs,
      if status == Open,
      the system shall transition to Closed
      and set label = "closed".
[D-4] When Close(by) occurs,
      if status == Closed and by == "",
      the system shall stay in Closed.
|}
  in
  let fs = check_spec (parse_string src) in
  expect_no_errors fs;
  let unused = List.filter (fun f -> f.kind = Unused) fs in
  List.iter (fun f -> Alcotest.(check bool) "is warning" true (f.severity = Warning)) unused;
  Alcotest.(check (list (pair (list string) string)))
    "unused declarations"
    [
      ([], "event Knock is declared but no rule handles it");
      ([ "D-1" ], "command Alarm is never emitted, so forbidding it (D-1) has no effect");
      ([], "command Unused is declared but never emitted");
      ([], "field spare of entity Door is never read or written");
      ([ "D-2" ], "param force of event Open is never used by the rules that handle it");
    ]
    (List.map (fun f -> (f.rule_ids, f.message)) unused);
  (* D-3 ignores [by], but D-4 reads it: not reported *)
  Alcotest.(check (option int)) "event line" (Some 6) (List.hd unused).line

let test_codegen_rejects_unresolved_names () =
  let model = Model.Ir.of_spec (parse_string escrow_spec_src) in
  let model =
    {
      model with
      event_rules =
        List.map
          (fun (r : Model.Ir.event_rule) -> { r with guard = Some (Var "ghost") })
          model.event_rules;
    }
  in
  match Codegen.Ts.generate model with
  | _ -> Alcotest.fail "expected Invalid_argument for an unresolved name"
  | exception Invalid_argument msg ->
      Alcotest.(check bool) "names the variable" true (contains_substring ~sub:"ghost" msg)

let () =
  Alcotest.run "orthos typecheck"
    [
      ( "typecheck",
        [
          Alcotest.test_case "misspelled field" `Quick test_tc_misspelled_field;
          Alcotest.test_case "misspelled state" `Quick test_tc_misspelled_state;
          Alcotest.test_case "type mismatch" `Quick test_tc_type_mismatch;
          Alcotest.test_case "non-Bool guard" `Quick test_tc_non_bool_guard;
          Alcotest.test_case "undeclared event" `Quick test_tc_undeclared_event;
          Alcotest.test_case "undeclared command" `Quick test_tc_undeclared_command;
          Alcotest.test_case "param mismatch" `Quick test_tc_param_mismatch;
          Alcotest.test_case "command arity and types" `Quick test_tc_command_arity_and_types;
          Alcotest.test_case "duplicate rule IDs" `Quick test_tc_duplicate_rule_ids;
          Alcotest.test_case "type names and imports" `Quick test_tc_type_names_and_imports;
          Alcotest.test_case "collections and calls" `Quick test_tc_collections_and_calls;
          Alcotest.test_case "declarations" `Quick test_tc_declarations;
          Alcotest.test_case "unused declarations" `Quick test_unused_declarations;
          Alcotest.test_case "codegen rejects unresolved names" `Quick
            test_codegen_rejects_unresolved_names;
        ] );
    ]
