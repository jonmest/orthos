open Ears.Ast
open Lint.Z3_check
open Test_util

let test_ts_codegen_from_ears () =
  let src =
    {|
domain Payment {
  entity Payment { amount: Int }
  states { Pending, Authorized, Captured, Refunded }
  initial Pending
  events { Capture(req_amount: Int) }
  commands { PersistState, NotifySettlement }
}

[POL-01] Every Payment shall have amount > 0.
[POL-02] While in Pending, a Payment shall not emit NotifySettlement.
[POL-03] When Capture(req_amount) occurs,
         if status == Authorized and req_amount == amount,
         the system shall transition to Captured
         and emit PersistState, NotifySettlement.
|}
  in
  let spec = parse_string src in
  let model = Model.Ir.of_spec spec in
  let ts = Codegen.Ts.generate model in
  let expect sub = Alcotest.(check bool) ("contains " ^ sub) true (contains_substring ~sub ts) in
  expect "export type PaymentState =";
  expect {|readonly tag: PaymentStatus;|};
  expect {|readonly amount: bigint;|};
  expect "export type PaymentEvent =";
  expect {|readonly tag: "Capture"; readonly req_amount: bigint|};
  expect "export type PaymentCommand =";
  expect {|readonly tag: "PersistState"; readonly state: PaymentState|};
  expect {|readonly tag: "NotifySettlement"|};
  expect "export function step(";
  expect {|case "Capture":|};
  expect {|statusOf(state) === "Authorized"|};
  expect {|event.req_amount === state.amount|};
  expect {|const nextState: PaymentState = { ...state, tag: "Captured" };|}

let test_ocaml_rust_and_sim_codegen () =
  let spec = parse_string escrow_spec_src in
  let model = Model.Ir.of_spec spec in

  let ml = Codegen.Ocaml.generate model in
  Alcotest.(check bool) "ocaml status type" true (contains_substring ~sub:"type status =" ml);
  Alcotest.(check bool)
    "ocaml step fn" true
    (contains_substring ~sub:"let step (state : state) (event : event)" ml);
  Alcotest.(check bool)
    "ocaml PersistState" true
    (contains_substring ~sub:"PersistState next_state" ml);

  let rs = Codegen.Rust.generate model in
  Alcotest.(check bool) "rust Status enum" true (contains_substring ~sub:"pub enum Status {" rs);
  Alcotest.(check bool)
    "rust step fn" true
    (contains_substring ~sub:"pub fn step(state: &EscrowState, event: EscrowEvent)" rs);
  Alcotest.(check bool)
    "rust PersistState" true
    (contains_substring ~sub:"EscrowCommand::PersistState(next_state.clone())" rs);

  let free =
    Model.Ir.of_spec
      (parse_string
         {|
domain Free {
  entity Free { }
  states { A }
  initial A
  events { }
  commands { }
}
|})
  in
  Alcotest.(check bool)
    "sim without commands emits an empty set" true
    (contains_substring ~sub:{|"#set": [],|} (Codegen.Sim_ts.generate free));
  let sim = Codegen.Sim_ts.generate ~core_module:"./escrow" model in
  Alcotest.(check bool) "sim imports core" true (contains_substring ~sub:{|from "./escrow"|} sim);
  Alcotest.(check bool)
    "sim has mulberry32" true
    (contains_substring ~sub:"export function mulberry32(seed: number)" sim);
  Alcotest.(check bool) "sim emits ITF" true (contains_substring ~sub:{|format: "ITF"|} sim)

let test_onboarding_string_and_updates () =
  let src =
    {|
domain Onboarding {
  entity Wizard {
    org_name: String,
    selected_app: String,
    general_accepted: Bool,
    app_agreements_accepted: Bool
  }
  states {
    OrgStep,
    AppStep,
    AgreementsStep,
    ConfirmStep,
    Submitting,
    Completed
  }
  initial OrgStep where org_name == ""
  events { SetOrgName(name: String), AcceptGeneral }
  commands { SubmitOnboarding }
}

[ONB-01] While in AppStep, Wizard shall have org_name != "".
[ONB-02] While in OrgStep, a Wizard shall not emit SubmitOnboarding.
[ONB-03] When SetOrgName(name: String) occurs,
         if status == OrgStep and name != "",
         the system shall transition to AppStep
         and set org_name = name.
[ONB-04] When AcceptGeneral() occurs,
         if status == AgreementsStep,
         the system shall stay in AgreementsStep
         and set general_accepted = true.
|}
  in
  let spec = parse_string src in
  expect_no_errors (check_spec spec);
  let ts = Codegen.Ts.generate (Model.Ir.of_spec spec) in
  Alcotest.(check bool)
    "TS org_name string field" true
    (contains_substring ~sub:"readonly org_name: string" ts);
  Alcotest.(check bool)
    "TS set org_name" true
    (contains_substring
       ~sub:
         {|const nextState: OnboardingState = { ...state, tag: "AppStep", org_name: event.name };|}
       ts);
  Alcotest.(check bool)
    "TS stay in AgreementsStep" true
    (contains_substring
       ~sub:
         {|const nextState: OnboardingState = { ...state, tag: "AgreementsStep", general_accepted: true };|}
       ts);
  let prop_ts = Codegen.Prop_ts.generate ~core_module:"./onboarding" (Model.Ir.of_spec spec) in
  Alcotest.(check bool)
    "prop test checkInvariants" true
    (contains_substring ~sub:"export function checkInvariants(" prop_ts);
  Alcotest.(check bool)
    "prop test ONB-01" true
    (contains_substring ~sub:{|violations.push("ONB-01")|} prop_ts);
  Alcotest.(check bool)
    "prop test ONB-02 boundary" true
    (contains_substring ~sub:{|violations.push("ONB-02")|} prop_ts);
  Alcotest.(check bool)
    "prop test Tier 1 runner" true
    (contains_substring ~sub:"export function runCorePropertyTests(" prop_ts);
  Alcotest.(check bool)
    "prop test Tier 2 conformance" true
    (contains_substring ~sub:"export function verifyShellConformance(" prop_ts)

let test_arithmetic_and_command_payloads () =
  let src =
    {|
domain Counter {
  entity Counter { count: Int, label: String }
  states { Active }
  initial Active
  events { Increment(tag: String) }
  commands { NotifyCount(tag: String, count: Int) }
}

[C-01] Every Counter shall have count >= 0.
[C-02] When Increment(tag: String) occurs,
       if status == Active and tag != "",
       the system shall stay in Active
       and set count = count + 1
       and emit NotifyCount(tag, count).
|}
  in
  let spec = parse_string src in
  expect_no_errors (check_spec spec);
  let model = Model.Ir.of_spec spec in
  let ts = Codegen.Ts.generate model in
  Alcotest.(check bool)
    "TS arithmetic + 1" true
    (contains_substring ~sub:"count: state.count + 1n" ts);
  Alcotest.(check bool)
    "TS command payload type" true
    (contains_substring
       ~sub:{|readonly tag: "NotifyCount"; readonly tag: string; readonly count: bigint|} ts
    || contains_substring ~sub:{|readonly tag: "NotifyCount";|} ts);
  let ml = Codegen.Ocaml.generate model in
  Alcotest.(check bool)
    "OCaml checked arithmetic + 1" true
    (contains_substring ~sub:"count = (state.count +! 1)" ml);
  let rs = Codegen.Rust.generate model in
  Alcotest.(check bool)
    "Rust checked arithmetic + 1" true
    (contains_substring ~sub:"count: int_add(state.count, 1)," rs);
  Alcotest.(check bool)
    "Rust command payload" true
    (contains_substring ~sub:"CounterCommand::NotifyCount {" rs)

(* Spec Int is unbounded (as in Z3); generated code must compute
   exactly (TS bigint) or fail loudly (Rust i64, OCaml int), never wrap. *)
let test_int_semantics () =
  let src =
    {|
domain Ledger {
  entity Ledger { balance: Int, holds: Map<Int, String> }
  states { Open }
  initial Open
  events { Adjust(delta: Int, key: Int) }
  commands { }
}

[L-01] When Adjust(delta: Int, key: Int) occurs,
       if status == Open and key in holds and delta > -5,
       the system shall stay in Open
       and set balance = balance - delta, holds = put(holds, key, "x").
|}
  in
  let model = Model.Ir.of_spec (parse_string src) in
  let ts = Codegen.Ts.generate model in
  let has name sub code = Alcotest.(check bool) name true (contains_substring ~sub code) in
  has "TS bigint field" {|readonly balance: bigint|} ts;
  has "TS Int-keyed map uses string keys" {|readonly holds: Readonly<Record<string, string>>|} ts;
  has "TS negative bigint literal" "event.delta > (-5n)" ts;
  has "TS map membership stringifies key" "hasOwnProperty.call(state.holds, String(event.key))" ts;
  has "TS put stringifies key" "[String(event.key)]: \"x\"" ts;
  let ml = Codegen.Ocaml.generate model in
  has "OCaml overflow exception" "exception Int_overflow of string" ml;
  has "OCaml checked sub" "(state.balance -! delta)" ml;
  let rs = Codegen.Rust.generate model in
  has "Rust checked sub helper" "a.checked_sub(b).expect(" rs;
  has "Rust checked sub" "int_sub(state.balance, delta)" rs;
  let prop = Codegen.Prop_ts.generate model in
  has "prop tests random bigint" "BigInt(Math.floor(rng() * 1000) - 50)" prop;
  has "prop tests bigint-safe stringify" {|typeof v === "bigint" ? `${v}n` : v|} prop;
  Alcotest.(check bool)
    "prop tests never call raw JSON.stringify on state" false
    (contains_substring ~sub:"JSON.stringify(res" prop);
  let sim = Codegen.Sim_ts.generate model in
  has "sim encodes Int as ITF #bigint" "balance: itf(state.balance)" sim

(* A spec with no events or commands. Its event types are empty, so the
   Rust and OCaml cores must not leave an unread parameter named (an
   unused-variable warning), and the TS prop tests and sim, having no event
   to generate, must not step. test/compile compiles and runs the same
   shape via examples/payment. *)
let test_codegen_without_events_or_commands () =
  let src =
    {|
domain Idle {
  entity Idle { n: Int }
  states { Waiting }
  initial Waiting
  events { }
  commands { }
}

[IDL-01] Every Idle shall have n >= 0.
|}
  in
  let model = Model.Ir.of_spec (parse_string src) in
  let has name sub code = Alcotest.(check bool) name true (contains_substring ~sub code) in
  has "Rust matches the empty event enum" "match event {}" (Codegen.Rust.generate model);
  has "OCaml ignores the event" "(_event : event)" (Codegen.Ocaml.generate model);
  has "prop tests take no steps" "const stepsPerSeed = 0;" (Codegen.Prop_ts.generate model);
  Alcotest.(check bool)
    "sim never picks an event" false
    (contains_substring ~sub:"pickEvent(rng, state)" (Codegen.Sim_ts.generate model))

(* BUG-08: a sub-machine value is its status in every target, typed by the
   imported spec's states. The parent's own Idle state does not clash with
   Sub::Idle. Each target compiles in the compile harness (order_saga, and
   ledger among its path specs). *)
let test_sub_machine_values_are_statuses () =
  let spec = parse_string sub_machine_parent_src in
  let imported_specs = [ ("Sub", parse_string sub_machine_child_src) ] in
  expect_no_errors (Ears.Typecheck.check ~imported_specs spec);
  let model = Model.Ir.of_spec ~imported_specs spec in
  let expect target code subs =
    List.iter
      (fun sub ->
        Alcotest.(check bool) (target ^ " has " ^ sub) true (contains_substring ~sub code))
      subs
  in
  let ts = Codegen.Ts.generate model in
  expect "TS" ts
    [
      {|export type SubStatus = "Idle" | "Running";|};
      "readonly main: SubStatus;";
      "readonly subs: Readonly<Record<string, SubStatus>>;";
      (* a missing key gets a status, never a partial child state *)
      {|subs: { ...state.subs, [event.id]: "Running" }|};
      {|state.subs[event.id] === "Idle"|};
    ];
  Alcotest.(check bool)
    "TS no longer imports the child's state" false
    (contains_substring ~sub:"import" ts);
  expect "TS sim" (Codegen.Sim_ts.generate model)
    [
      "subs: itf(state.subs),";
      "main: state.main,";
      {|s: (["Idle", "Running"] as const)[Math.floor(rng() * 2)]|};
    ];
  expect "TS prop test" (Codegen.Prop_ts.generate model)
    [ {|s: (["Idle", "Running"] as const)[Math.floor(rng() * 2)]|} ];
  expect "Rust" (Codegen.Rust.generate model)
    [
      "pub enum SubStatus {\n    Idle,\n    Running,\n}";
      "    main: SubStatus,";
      "    subs: std::collections::BTreeMap<String, SubStatus>,";
      "    pub fn main(&self) -> SubStatus {";
      "    pub fn subs(&self) -> &std::collections::BTreeMap<String, SubStatus> {";
      "map.insert(id.clone(), SubStatus::Running)";
      "state.subs[&id] == SubStatus::Idle";
      "Force { s: SubStatus }";
    ];
  expect "OCaml" (Codegen.Ocaml.generate model)
    [
      "module Sub_status = struct\n  type t =\n    | Idle\n    | Running\n\n";
      "  let of_name = function \"Idle\" -> Some Idle | \"Running\" -> Some Running | _ -> None\n\
       end";
      "main : Sub_status.t;";
      "subs : (string * Sub_status.t) list;";
      "((id, Sub_status.Running) :: List.remove_assoc id state.subs)";
      "((List.assoc id state.subs) = Sub_status.Idle)";
    ];
  match Model.Ir.of_spec spec with
  | _ -> Alcotest.fail "a sub-machine type needs its imported spec"
  | exception Invalid_argument _ -> ()

let test_collections_and_imports () =
  let src =
    {|
import "./extension.orthos" as Extension

domain Registry {
  entity Registry {
    loaded: Set<String>,
    registry: Map<String, String>,
    req: String
  }
  states { Ready, Resolving }
  initial Ready
  events {
    Load(rid: String),
    Register(iface: String, rid: String),
    Resolve(iface: String)
  }
  commands { }
}

[R-01] While in Resolving, Registry shall have req in registry.
[R-02] When Load(rid: String) occurs,
       if status == Ready and rid != "",
       the system shall stay in Ready
       and set loaded = add(loaded, rid).
[R-03] When Register(iface: String, rid: String) occurs,
       if status == Ready and rid in loaded and iface != "",
       the system shall stay in Ready
       and set registry = put(registry, iface, rid).
[R-04] When Resolve(iface: String) occurs,
       if status == Ready and iface in registry,
       the system shall transition to Resolving
       and set req = iface.
|}
  in
  let spec = parse_string src in
  Alcotest.(check int) "imports" 1 (List.length spec.imports);
  expect_no_errors (check_spec spec);
  let ts = Codegen.Ts.generate (Model.Ir.of_spec spec) in
  Alcotest.(check bool)
    "TS Set field" true
    (contains_substring ~sub:"readonly loaded: readonly string[]" ts);
  Alcotest.(check bool)
    "TS Map field" true
    (contains_substring ~sub:"readonly registry: Readonly<Record<string, string>>" ts)

let test_doc_and_viz_export () =
  let spec = parse_string escrow_spec_src in
  let md = Reports.Doc.generate_markdown spec in
  Alcotest.(check bool)
    "MD header" true
    (contains_substring ~sub:"# Escrow — Domain Specification" md);
  Alcotest.(check bool) "MD mermaid" true (contains_substring ~sub:"stateDiagram-v2" md);
  Alcotest.(check bool)
    "MD transition matrix" true
    (contains_substring ~sub:"## Transition Matrix" md);
  let html = Reports.Viz.generate_html spec in
  Alcotest.(check bool) "HTML doctype" true (contains_substring ~sub:"<!DOCTYPE html>" html);
  Alcotest.(check bool) "HTML SVG export" true (contains_substring ~sub:"Export SVG" html);
  Alcotest.(check bool) "HTML PNG export" true (contains_substring ~sub:"Export PNG" html)

(* Strings in generated code are literals of the target language *)
let test_codegen_string_literals () =
  let model =
    Model.Ir.of_spec
      (parse_string
         (wallet_with_rules
            {|
[W-04] When Deposit(amt) occurs, if status == Open and amt <= 0,
       the system shall reject with "für \ amounts".|}))
  in
  let has what sub code =
    if not (contains_substring ~sub code) then
      Alcotest.failf "%s: expected %S in:\n%s" what sub code
  in
  has "TS keeps UTF-8, escapes backslash" {|reason: "für \\ amounts"|} (Codegen.Ts.generate model);
  has "Rust keeps UTF-8, escapes backslash" {|reason: "für \\ amounts"|}
    (Codegen.Rust.generate model);
  has "OCaml escapes bytes" {|reason = "f\195\188r \\ amounts"|} (Codegen.Ocaml.generate model)

let test_rust_no_events () =
  let rs =
    Codegen.Rust.generate
      (Model.Ir.of_spec
         (parse_string (payment_with_rules "[P-1] Every Payment shall have amount > 0.\n")))
  in
  Alcotest.(check bool)
    "empty match, unused state" true
    (contains_substring
       ~sub:
         "pub fn step(_state: &PaymentState, event: PaymentEvent) -> PaymentOutcome {\n\
         \    match event {}\n\
          }"
       rs)

(* [{ state with ... }] that lists every field is OCaml warning 23 *)
let test_ocaml_update_of_every_field () =
  let ml =
    Codegen.Ocaml.generate
      (Model.Ir.of_spec
         (parse_string
            {|
domain Bag {
  entity Bag { items: Set<String> }
  states { Open }
  initial Open
  events { Add(x: String) }
  commands { }
}
[B-1] When Add(x) occurs, if status == Open,
      the system shall stay in Open and set items = add(items, x).
|}))
  in
  Alcotest.(check bool)
    "record without with" true
    (contains_substring ~sub:"let next_state = { status = Open; items = " ml)

let () =
  Alcotest.run "orthos codegen"
    [
      ( "codegen",
        [
          Alcotest.test_case "TS codegen from EARS" `Quick test_ts_codegen_from_ears;
          Alcotest.test_case "OCaml, Rust, and TS sim codegen" `Quick
            test_ocaml_rust_and_sim_codegen;
          Alcotest.test_case "Onboarding String & set updates" `Quick
            test_onboarding_string_and_updates;
          Alcotest.test_case "Int semantics across targets" `Quick test_int_semantics;
          Alcotest.test_case "arithmetic & command payloads" `Quick
            test_arithmetic_and_command_payloads;
          Alcotest.test_case "Set, Map, and modular imports" `Quick test_collections_and_imports;
          Alcotest.test_case "no events or commands" `Quick test_codegen_without_events_or_commands;
          Alcotest.test_case "sub-machine values are statuses (BUG-08)" `Quick
            test_sub_machine_values_are_statuses;
          Alcotest.test_case "PO Markdown doc & interactive HTML viz" `Quick test_doc_and_viz_export;
        ] );
      ( "codegen literals",
        [
          Alcotest.test_case "string literals per target" `Quick test_codegen_string_literals;
          Alcotest.test_case "Rust core without events" `Quick test_rust_no_events;
          Alcotest.test_case "OCaml update of every field" `Quick test_ocaml_update_of_every_field;
        ] );
    ]
