open Ears.Ast
open Ears.Finding
open Lint.Z3_check
open Test_util

(* A cart that starts as [initial] declares, with extra [rules] *)
let cart ?(rules = "") initial =
  Printf.sprintf
    {|
domain Cart {
  entity Cart { total: Int, coupon: String, paid: Bool, items: Set<String> }
  states { Open, CheckedOut }
  %s
  events { AddItem(sku: String, price: Int), CheckOut }
  commands { }
}

[C-01] Every Cart shall have total >= 0.
[C-02] While in CheckedOut, Cart shall have paid.
[C-03] When AddItem(sku, price) occurs, if status == Open and price > 0,
       the system shall stay in Open
       and set total = total + price, items = add(items, sku).
[C-04] When AddItem(sku, price) occurs, if status == Open and price <= 0,
       the system shall reject with "an item needs a positive price".
[C-05] When CheckOut occurs, if status == Open,
       the system shall transition to CheckedOut and set paid = true.
%s|}
    initial rules

let cart_initial = {|initial Open where total == 0 and coupon == "" and not paid|}

let test_initial_parse () =
  let spec = parse_string (cart cart_initial) in
  Alcotest.(check string) "state" "Open" spec.initial.init_state;
  Alcotest.(check int) "line" 5 spec.initial.init_line;
  Alcotest.(check bool) "has a predicate" true (Option.is_some spec.initial.init_where);
  expect_no_errors (check_spec spec);
  let bare = parse_string (cart "initial Open") in
  Alcotest.(check bool) "where is optional" true (Option.is_none bare.initial.init_where);
  match Ears.Parse.spec_of_string (cart "") with
  | Ok _ -> Alcotest.fail "a spec without an initial declaration must not parse"
  | Error e ->
      Alcotest.(check int) "reported after the states block" 4 e.line;
      if not (contains_substring ~sub:"missing initial declaration" e.message) then
        Alcotest.failf "unexpected message: %s" e.message

let test_initial_typecheck () =
  let initial_error kind decl sub =
    let f = the_type_error kind (cart decl) in
    Alcotest.(check (list string)) "rule ids" [ "initial" ] f.rule_ids;
    Alcotest.(check (option int)) "line" (Some 5) f.line;
    check_message f sub
  in
  initial_error UnknownName "initial Opn" "unknown state Opn (did you mean Open?)";
  initial_error TypeMismatch "initial Open where total + 1"
    "the initial predicate must be Bool, but `total + 1` is Int";
  (* Only entity fields are in scope, not event params *)
  initial_error UnknownName "initial Open where price == 0" "unknown name price";
  initial_error InvalidInitial {|initial Open where "a" in items|}
    "cannot constrain items: Set and Map fields start empty"

let test_initial_unsatisfiable () =
  let no_initial ?rules decl =
    let f = the_finding NoInitialState (check_spec (parse_string (cart ?rules decl))) in
    Alcotest.(check bool) "is error" true (f.severity = Error);
    Alcotest.(check (option int)) "line" (Some 5) f.line;
    sorted_ids f
  in
  Alcotest.(check (list string))
    "the predicate contradicts an invariant" [ "C-01"; "initial" ]
    (no_initial "initial Open where total < 0");
  Alcotest.(check (list string))
    "a state invariant applies in the initial state" [ "C-02"; "initial" ]
    (no_initial "initial CheckedOut where not paid");
  Alcotest.(check (list string))
    "a predicate that contradicts itself" [ "initial" ]
    (no_initial "initial Open where total > 5 and total < 3");
  Alcotest.(check (list string))
    "collections start empty" [ "C-06"; "initial" ]
    (no_initial ~rules:{|[C-06] While in Open, Cart shall have "gift" in items.|} cart_initial);
  (* A state invariant of another state does not apply *)
  expect_no_errors (check_spec (parse_string (cart "initial Open where not paid")))

(* create builds the initial state from field values and validates it; the
   compile harness runs it in every target (test/compile/create) *)
let test_initial_create_codegen () =
  let model = Model.Ir.of_spec (parse_string (cart cart_initial)) in
  let has what sub code =
    if not (contains_substring ~sub code) then
      Alcotest.failf "%s: expected %S in:\n%s" what sub code
  in
  let ts = Codegen.Ts.generate model in
  has "TS init type"
    "export type CartInit = {\n\
    \  readonly total: bigint;\n\
    \  readonly coupon: string;\n\
    \  readonly paid: boolean;\n\
     };"
    ts;
  has "TS result type" "  | { readonly ok: false; readonly errors: readonly RestoreError[] };" ts;
  has "TS signature" "export function create(init: CartInit): CartCreateResult {" ts;
  has "TS state"
    {|const state = { tag: "Open", total: init.total, coupon: init.coupon, paid: init.paid, items: [] } as unknown as CartState;|}
    ts;
  has "TS predicate" {|errors.push({ kind: "invariant", rule: "initial" });|} ts;
  has "TS invariant"
    "if (!(state.total >= 0n)) {\n    errors.push({ kind: \"invariant\", rule: \"C-01\" });\n  }" ts;
  (* Another state's invariant is checked only in that state *)
  has "TS: another state's invariant"
    "if (tag === \"CheckedOut\" && !(state.paid)) {\n\
    \    errors.push({ kind: \"invariant\", rule: \"C-02\" });\n\
    \  }"
    ts;
  has "TS: create checks the invariants" "errors.push(...invariantErrors(state));" ts;
  let rs = Codegen.Rust.generate model in
  has "Rust init struct"
    "pub struct CartInit {\n    pub total: i64,\n    pub coupon: String,\n    pub paid: bool,\n}" rs;
  has "Rust signature" "pub fn create(init: CartInit) -> Result<CartState, Vec<RestoreError>> {" rs;
  has "Rust status and collections"
    "        status: Status::Open,\n\
    \        total: init.total,\n\
    \        coupon: init.coupon,\n\
    \        paid: init.paid,\n\
    \        items: Vec::new(),\n"
    rs;
  has "Rust invariant"
    "    if !(state.total >= 0) {\n\
    \        errors.push(RestoreError::Invariant { rule: \"C-01\" });\n\
    \    }"
    rs;
  has "Rust: another state's invariant" "    if state.status == Status::CheckedOut && !state.paid {"
    rs;
  let ml = Codegen.Ocaml.generate model in
  has "OCaml signature"
    "let create ~(total : int) ~(coupon : string) ~(paid : bool) : (state, restore_error list) \
     result =\n\
    \  let state = { status = Open; total; coupon; paid; items = [] } in"
    ml;
  has "OCaml invariant" {|("C-01", (state.total >= 0));|} ml;
  has "OCaml predicate" {|[ Invariant "initial" ]) @ invariant_errors state|} ml;
  has "OCaml: another state's invariant" {|("C-02", state.status <> CheckedOut || state.paid);|} ml;
  (* Without inputs or conditions *)
  let bare =
    Model.Ir.of_spec
      (parse_string
         {|
domain Bag {
  entity Bag { items: Set<String> }
  states { Open }
  initial Open
  events { }
  commands { }
}
|})
  in
  has "TS without inputs" "export type BagInit = Record<string, never>;" (Codegen.Ts.generate bare);
  has "Rust without inputs" "pub fn create(_init: BagInit) -> Result<BagState, Vec<RestoreError>> {"
    (Codegen.Rust.generate bare);
  has "Rust without conditions"
    "fn invariant_errors(_state: &BagState) -> Vec<RestoreError> {\n    Vec::new()\n}"
    (Codegen.Rust.generate bare);
  has "Rust without a predicate" "    let errors = invariant_errors(&state);\n"
    (Codegen.Rust.generate bare);
  has "OCaml without inputs"
    "let create () : (state, restore_error list) result =\n\
    \  let state = { status = Open; items = [] } in\n\
    \  let errors = invariant_errors state in\n"
    (Codegen.Ocaml.generate bare)

(* BUG-10: Set and Map values replay as unordered collections *)
let test_trace_collections_unordered () =
  let spec =
    parse_string
      {|
domain Bag {
  entity Bag { tags: Set<Int>, counts: Map<String, Int> }
  states { First, Second, Third }
  initial First
  events { Fill, Next }
  commands { Save }
}

[BAG-01] When Fill() occurs, if status == First,
         the system shall transition to Second
         and set tags = add(add(tags, 1), 2),
             counts = put(put(counts, "a", 1), "b", 2).
[BAG-02] When Next() occurs, if status == Second,
         the system shall transition to Third.
|}
  in
  let state i status tags counts =
    Printf.sprintf
      {|{ "#meta": { "index": %d }, "current": { "status": { "tag": %S }, "tags": { "#set": [ %s ] }, "counts": { %s } }, "lastEmitted": { "#set": [] } }|}
      i status tags counts
  in
  let trace states = Printf.sprintf {|{ "states": [ %s ] }|} (String.concat ", " states) in
  let reasons t =
    match Traces.Trace.verify_trace spec t with
    | Ok _ -> []
    | Error vs -> List.map Traces.Trace.string_of_violation vs
  in
  (* the spec adds 1 then 2; the trace lists them the other way round, and a
     step that updates neither field keeps them in yet another order *)
  Alcotest.(check (list string))
    "reordered" []
    (reasons
       (trace
          [
            state 0 "First" "" "";
            state 1 "Second" "2, 1" {|"b": 2, "a": 1|};
            state 2 "Third" "1, 2" {|"a": 1, "b": 2|};
          ]));
  Alcotest.(check int)
    "real set difference fails" 1
    (List.length
       (reasons (trace [ state 0 "First" "" ""; state 1 "Second" "1, 3" {|"a": 1, "b": 2|} ])));
  Alcotest.(check int)
    "real map difference fails" 1
    (List.length
       (reasons (trace [ state 0 "First" "" ""; state 1 "Second" "2, 1" {|"b": 3, "a": 1|} ])));
  Alcotest.(check int)
    "a kept collection that changes fails" 1
    (List.length
       (reasons
          (trace
             [
               state 0 "First" "" "";
               state 1 "Second" "1, 2" {|"a": 1, "b": 2|};
               state 2 "Third" "1" {|"a": 1, "b": 2|};
             ])))

(* BUG-11: a bracket after an expression indexes; a rule ID starts a rule *)
let test_lexer_brackets () =
  let src =
    {|// rules may be indented and follow comments
domain Ledger {
  entity Ledger { holds: Map<Int, Int> }
  states { Open }
  initial Open
  events { Touch(key: Int) }
  commands { }
}

[L-01] Every Ledger shall have holds[1] >= 0 or holds[ 1 ] >= 0.
  // another rule, indented
  [L-02] Every Ledger shall have holds[2] >= 0.
[L-03] When Touch(key) occurs, if status == Open and key in holds and holds[key] > 0,
       the system shall stay in Open.
|}
  in
  let spec = parse_string src in
  Alcotest.(check (list string))
    "rule ids" [ "L-01"; "L-02"; "L-03" ]
    (List.map (fun (r : Ears.Ast.rule) -> r.id) spec.rules);
  let fail_message src =
    match Ears.Parse.spec_of_string src with
    | Ok _ -> Alcotest.fail "expected an error"
    | Error e -> e.message
  in
  let bad id =
    Printf.sprintf
      "domain D {\n\
      \  entity D { x: Int }\n\
      \  states { A }\n\
      \  initial A\n\
      \  events { }\n\
      \  commands { }\n\
       }\n\n\
       [%s] Every D shall have x >= 0.\n"
      id
  in
  Alcotest.(check string)
    "lowercase rule id"
    "malformed rule ID [LC-04a]: rule IDs use only uppercase letters, digits, '-' and '_'"
    (fail_message (bad "LC-04a"));
  Alcotest.(check bool)
    "uppercase is fine" true
    (Result.is_ok (Ears.Parse.spec_of_string (bad "LC-04")))

(* orthos verify: the first trace state must be a valid initial state *)
let test_initial_trace () =
  let spec = parse_string (cart cart_initial) in
  let first ~status ~total ~items =
    Printf.sprintf
      {|{ "states": [ { "#meta": { "index": 0 }, "current": { "status": { "tag": %S }, "total": %d, "coupon": "", "paid": %b, "items": { "#set": [ %s ] } } } ] }|}
      status total (status = "CheckedOut")
      (String.concat ", " (List.map (Printf.sprintf "%S") items))
  in
  let reasons trace =
    match Traces.Trace.verify_trace spec trace with
    | Ok _ -> []
    | Error vs -> List.map Traces.Trace.string_of_violation vs
  in
  Alcotest.(check (list string)) "valid" [] (reasons (first ~status:"Open" ~total:0 ~items:[]));
  Alcotest.(check (list string))
    "wrong state"
    [
      "State #0: not a valid initial state: it is in CheckedOut, but the spec starts in Open";
      "State #0: not a valid initial state: the initial predicate [initial] does not hold";
    ]
    (reasons (first ~status:"CheckedOut" ~total:0 ~items:[]));
  Alcotest.(check (list string))
    "predicate"
    [ "State #0: not a valid initial state: the initial predicate [initial] does not hold" ]
    (reasons (first ~status:"Open" ~total:5 ~items:[]));
  Alcotest.(check (list string))
    "collections start empty"
    [ "State #0: not a valid initial state: items is not empty; Set and Map fields start empty" ]
    (reasons (first ~status:"Open" ~total:0 ~items:[ "gift" ]))

(* Doc and viz start from the declared initial state, not the first one *)
let test_initial_doc_viz () =
  let spec = parse_string (cart "initial CheckedOut where paid and total == 0") in
  let has what sub text =
    if not (contains_substring ~sub text) then
      Alcotest.failf "%s: expected %S in:\n%s" what sub text
  in
  let md = Reports.Doc.generate_markdown spec in
  has "Mermaid start" "stateDiagram-v2\n    [*] --> CheckedOut\n" md;
  has "initial section"
    "## Initial State\n\n\
     Every `Cart` starts in **CheckedOut**, with `paid and total == 0`. Its field values also \
     satisfy the invariants of CheckedOut; Set and Map fields start empty.\n"
    md;
  Alcotest.(check bool) "not the first state" false (contains_substring ~sub:"[*] --> Open" md);
  let html = Reports.Viz.generate_html spec in
  has "viz initial" {|"initial":{"state":"CheckedOut","where":"paid and total == 0"}|} html;
  has "viz marks it" "const isInitial = s === SPEC.initial.state;" html;
  has "viz lays out from it" "depth[SPEC.initial.state] = 0;" html;
  has "viz without a predicate" {|"initial":{"state":"Open","where":null}|}
    (Reports.Viz.generate_html (parse_string (cart "initial Open")))

let () =
  Alcotest.run "orthos initial_state"
    [
      ( "initial state",
        [
          Alcotest.test_case "parse" `Quick test_initial_parse;
          Alcotest.test_case "type check" `Quick test_initial_typecheck;
          Alcotest.test_case "unsatisfiable" `Quick test_initial_unsatisfiable;
          Alcotest.test_case "create in every target" `Quick test_initial_create_codegen;
          Alcotest.test_case "trace starts in it" `Quick test_initial_trace;
          Alcotest.test_case "lexer brackets" `Quick test_lexer_brackets;
          Alcotest.test_case "collections replay unordered" `Quick test_trace_collections_unordered;
          Alcotest.test_case "doc and viz" `Quick test_initial_doc_viz;
        ] );
    ]
