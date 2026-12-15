(* What generated TypeScript imports, defines and names follows from its code, in
   every mode. That the output type-checks is tested in test/compile. *)

open Test_util
module L = Codegen.Layout
module Identifiers = Codegen.Ts_identifiers

let reads code = Identifiers.(mem (read_by (L.text code)))

let check_reads code expected name =
  Alcotest.(check bool) (name ^ " in " ^ code) expected (reads code name)

let test_identifiers () =
  check_reads "const x = intDiv(a, b);" true "intDiv";
  check_reads "const x = intDivision(a, b);" false "intDiv";
  check_reads "return { outcome, state };" true "state";
  check_reads "return { ...state, tag };" true "state";
  check_reads "return ok ? event : state;" true "event";
  (* members, keys and declarations are not read *)
  check_reads "return world.event;" false "event";
  check_reads "return { event: 1 };" false "event";
  check_reads "const event: Event = next;" false "event";
  check_reads "const event: Event = next;" true "Event";
  (* nor are words *)
  check_reads {|return { reason: "the \"event\" is late: event" };|} false "event";
  check_reads {|return f("a", event);|} true "event";
  check_reads "// the event\nreturn state;" false "event";
  check_reads "/** the\n * event */ return state;" false "event";
  check_reads "/** the\n * event */ return state;" true "state"

let test_parameter () =
  let name = Identifiers.(parameter (read_by (L.line "return state.tag;"))) in
  Alcotest.(check (list string))
    "unread is marked" [ "state"; "_fns" ]
    (List.map name [ "state"; "fns" ])

let order_src =
  {|
domain Order {
  type Percent = Int in 0..100

  entity Attempt { tries: Int, progress: Percent }
  states { Idle, Running, Done }
  initial Idle where tries == 0 and progress == 0
  terminal Done
  events { Start, Report(value: Percent), Finish(event: String), Cancel }
  commands { Log(event: String) }
}

[O-01] Every Attempt shall have tries >= 0.
[O-02] When Start() occurs, if status == Idle,
       the system shall transition to Running and set tries = tries + 1, progress = 50.
[O-03] When Report(value: Percent) occurs, if status == Running,
       the system shall stay and set progress = value.
[O-04] When Finish(event: String) occurs, if status == Running,
       the system shall transition to Done and emit Log(event).
[O-05] When Cancel() occurs, if status == Running,
       the system shall reject with "the event came too late".
|}

let model () = Model.Ir.of_spec (parse_string order_src)
let expect code sub = Alcotest.(check bool) ("contains " ^ sub) true (contains sub code)
let refuse code sub = Alcotest.(check bool) ("does not contain " ^ sub) false (contains sub code)

let test_handlers_take_what_they_read () =
  let ts = Codegen.Ts.generate (model ()) in
  expect ts "function handleStart(state: OrderState): OrderStepResult {";
  expect ts "return handleStart(state);";
  (* [event] in a reason is not the parameter *)
  expect ts "function handleCancel(state: OrderState): OrderStepResult {";
  expect ts {|event: Extract<OrderEvent, { readonly tag: "Finish" }>|};
  expect ts "return handleFinish(state, event);"

let test_unit_events_are_two_lines () =
  expect
    (Codegen.Ts.generate (model ()))
    {|    case "Start":
      return { ok: true, event: { tag: "Start" } };
|}

let test_documentation_reads_for_any_name () =
  let model = model () in
  List.iter
    (fun code ->
      refuse code "a Attempt";
      refuse code "A Attempt")
    [ Codegen.Ts.generate model; Codegen.Rust.generate model; Codegen.Ocaml.generate model ]

let test_modules_define_the_helpers_they_call () =
  let files = Codegen.Ts.generate_modular (model ()) in
  let file name = List.assoc name files in
  expect (file "core.ts") "function unwrapChecked<T>(";
  refuse (file "types.ts") "unwrapChecked";
  refuse (file "codec.ts") "unwrapChecked";
  (* each imports the types it names, and no other *)
  expect (file "core.ts") "  OrderCommandHandlers,\n";
  refuse (file "codec.ts") "OrderCommandHandlers";
  refuse (file "codec.ts") "  OrderEvent,\n"

let test_number_mode_has_no_bigint () =
  let model = model () in
  let generated =
    [
      ("core", Codegen.Ts.generate ~use_number:true model);
      ("tests", Codegen.Prop_ts.generate ~use_number:true model);
    ]
    @ Codegen.Ts.generate_modular ~use_number:true model
  in
  List.iter (fun (_, code) -> refuse code "BigInt(") generated;
  expect (Codegen.Prop_ts.generate model) "BigInt("

let () =
  Alcotest.run "TypeScript output"
    [
      ( "identifiers",
        [
          Alcotest.test_case "what code reads" `Quick test_identifiers;
          Alcotest.test_case "unread parameters" `Quick test_parameter;
        ] );
      ( "output",
        [
          Alcotest.test_case "handlers take what they read" `Quick test_handlers_take_what_they_read;
          Alcotest.test_case "events without parameters" `Quick test_unit_events_are_two_lines;
          Alcotest.test_case "doc comments" `Quick test_documentation_reads_for_any_name;
          Alcotest.test_case "modules" `Quick test_modules_define_the_helpers_they_call;
          Alcotest.test_case "--ts-number" `Quick test_number_mode_has_no_bigint;
        ] );
    ]
