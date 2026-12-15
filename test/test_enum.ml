open Ears.Ast
open Ears.Finding
open Lint.Z3_check
open Test_util

let pool_src ?(events = "Add(slot: Slot), Close")
    ?(fields = "load: Map<Slot, Int>, pick: Slot, cap: Int")
    ?(initial = "cap == 2 and all s: Slot (load[s] == 0)") ?(decls = "") rules =
  Printf.sprintf
    {|
domain Pool {
  enum Slot { A, B, C }
%s  entity Pool { %s }
  states { Open, Closed }
  initial Open where %s
  terminal Closed
  events { %s }
  commands { Added(slot: Slot) }
}
%s|}
    decls fields initial events rules

let pool_rules =
  {|
[P-01] Every Pool shall have all s: Slot (load[s] <= cap).
[P-02] When Add(slot: Slot) occurs, if status == Open and load[slot] < cap,
       the system shall stay and set load = put(load, slot, load[slot] + 1), pick = slot
       and emit Added(slot).
[P-03] When Add(slot: Slot) occurs, if status == Closed or load[slot] >= cap,
       the system shall reject with "full".
[P-04] When Close occurs, if status == Open and any s: Slot (load[s] > 0),
       the system shall transition to Closed.
[P-05] When Close occurs, if status == Closed or all s: Slot (load[s] <= 0),
       the system shall ignore because "nothing to close".
|}

let pool = pool_src pool_rules

let test_enum_parse_and_elaborate () =
  let spec = parse_string pool in
  Alcotest.(check (list (pair string (list string))))
    "enums"
    [ ("Slot", [ "A"; "B"; "C" ]) ]
    (List.map (fun e -> (e.enum_name, e.enum_values)) spec.enums);
  Alcotest.(check bool)
    "field types resolve to the enum" true
    (List.assoc "load" spec.fields = TMap (TEnum "Slot", TInt)
    && List.assoc "pick" spec.fields = TEnum "Slot");
  expect_no_findings (typecheck pool);
  let elaborated = Ears.Elaborate.spec spec in
  let invariant =
    match (List.hd elaborated.rules).kind with
    | Ubiquitous { predicate; _ } -> string_of_expr predicate
    | _ -> Alcotest.fail "P-01 is an invariant"
  in
  Alcotest.(check string)
    "all expands over every value, in order"
    "load[Slot::A] <= cap and load[Slot::B] <= cap and load[Slot::C] <= cap" invariant;
  let close_guard =
    match (List.nth elaborated.rules 3).kind with
    | EventDriven { guard = Some g; _ } -> string_of_expr g
    | _ -> Alcotest.fail "P-04 has a guard"
  in
  Alcotest.(check string)
    "any expands to a disjunction"
    "status == Open and (load[Slot::A] > 0 or load[Slot::B] > 0 or load[Slot::C] > 0)" close_guard;
  Alcotest.(check bool) "idempotent" true (Ears.Elaborate.spec elaborated = elaborated);
  expect_no_findings (check_spec spec)

let test_enum_type_errors () =
  let expect what src kind sub =
    match List.map (fun f -> (string_of_kind f.kind, f.message)) (type_errors src) with
    | [ (k, msg) ] when k = kind && contains_substring ~sub msg -> ()
    | errs ->
        Alcotest.failf "%s: expected one %s containing %S, got:\n%s" what kind sub
          (String.concat "\n" (List.map (fun (k, m) -> k ^ ": " ^ m) errs))
  in
  let with_invariant inv = pool_src (pool_rules ^ "[P-09] Every Pool shall have " ^ inv ^ ".\n") in
  expect "unknown value" (with_invariant "pick != Slot::D") "unknown-name" "unknown value Slot::D";
  expect "quantifier over a non-enum"
    (with_invariant "all s: Int (s > 0)")
    "type-mismatch" "quantifiers range only over enums";
  expect "no ordering" (with_invariant "pick < Slot::B") "type-mismatch"
    "`pick < Slot::B` applies < to values of enum Slot, which have no order";
  expect "no mixing with Int" (with_invariant "pick == 1") "type-mismatch"
    "cannot compare Slot with Int";
  expect "a total map holds every key"
    (with_invariant "Slot::A in load")
    "type-mismatch" "a map keyed by an enum is total";
  expect "the quantified variable shadows a field"
    (with_invariant "all cap: Slot (load[cap] >= 0)")
    "duplicate-declaration" "the quantified variable cap shadows";
  expect "total maps are fields only"
    (pool_src ~events:"Add(slot: Slot), Close, Load(m: Map<Slot, Int>)" pool_rules)
    "type-mismatch" "may only be the type of an entity field";
  expect "total map values are scalars"
    (pool_src ~fields:"load: Map<Slot, Int>, pick: Slot, cap: Int, sets: Map<Slot, Set<Int>>"
       pool_rules)
    "type-mismatch"
    "the values of a map keyed by an enum are Int, Bool, String, an enum or a named type";
  expect "values listed once"
    (pool_src ~decls:"  enum Mode { On, On }\n" pool_rules)
    "duplicate-declaration" "enum Mode lists On twice";
  expect "capitalized values"
    (pool_src ~decls:"  enum Mode { on, Off }\n" pool_rules)
    "duplicate-declaration" "on must start with an upper-case letter";
  expect "reserved names"
    (pool_src ~decls:"  enum Command { X }\n" pool_rules)
    "duplicate-declaration" "enum Command takes a name";
  expect "the initial predicate may constrain total maps, not partial ones"
    (pool_src ~fields:"load: Map<Slot, Int>, pick: Slot, cap: Int, seen: Map<String, Int>"
       ~initial:"cap == 2 and all s: Slot (load[s] == 0) and \"x\" in seen" pool_rules)
    "invalid-initial" "cannot constrain seen"

(* An Add rule for some slots only: the gap and overlap witnesses are enum
   values *)
let test_enum_overlap_and_gap () =
  let src add_guards =
    pool_src
      (String.concat "\n"
         (List.mapi
            (fun i g ->
              Printf.sprintf
                "[A-%d] When Add(slot: Slot) occurs, if %s, the system shall stay and set pick = \
                 slot%s."
                i g
                (* different outcomes: an overlap, not a redundant rule *)
                (if i = 0 then " and emit Added(slot)" else ""))
            add_guards)
      ^ "\n[C-01] When Close occurs, the system shall transition to Closed.\n")
  in
  let witness_slot kind fs =
    match List.find_opt (fun f -> f.kind = kind) fs with
    | Some { witness = Some w; _ } -> List.assoc_opt "slot" w
    | Some _ | None -> Alcotest.failf "no %s with a witness" (string_of_kind kind)
  in
  let fs = check_spec (parse_string (src [ "slot == Slot::A"; "slot != Slot::B" ])) in
  Alcotest.(check bool)
    "overlap at A" true
    (witness_slot OverlappingGuards fs = Some (Enum ("Slot", "A")));
  let fs = check_spec (parse_string (src [ "slot == Slot::A"; "slot == Slot::B" ])) in
  Alcotest.(check bool) "gap at C" true (witness_slot CoverageGap fs = Some (Enum ("Slot", "C")))

let test_enum_bmc () =
  (* Without the bound in P-02 the load of a slot can pass the cap *)
  let src =
    pool_src
      {|
[P-01] Every Pool shall have all s: Slot (load[s] <= cap).
[P-02] When Add(slot: Slot) occurs, if status == Open,
       the system shall stay and set load = put(load, slot, load[slot] + 1), pick = slot.
[P-04] When Close occurs, the system shall transition to Closed.
|}
  in
  match List.find_opt (fun f -> f.kind = InvariantViolation) (check_spec (parse_string src)) with
  | Some { counterexample = Some cex; witness = Some w; _ } ->
      let load = List.assoc "load" w in
      (match load with
      | Map entries ->
          Alcotest.(check (list string))
            "every key, in order"
            [ "Slot::A"; "Slot::B"; "Slot::C" ]
            (List.map (fun (k, _) -> string_of_value k) entries);
          Alcotest.(check bool)
            "one key is at the cap" true
            (List.exists (fun (_, v) -> v = Int 2) entries)
      | _ -> Alcotest.failf "load is %s" (string_of_value load));
      Alcotest.(check int) "three Adds" 3 (List.length cex.steps);
      Alcotest.(check bool)
        "enum params in the steps" true
        (List.for_all
           (fun (s : step) ->
             match s.params with [ ("slot", Enum ("Slot", _)) ] -> true | _ -> false)
           cex.steps)
  | Some _ | None -> Alcotest.fail "expected an invariant violation with a path"

let test_enum_json () =
  let file =
    temp_file ~suffix:".orthos"
      (pool_src
         {|
[P-02] When Add(slot: Slot) occurs, if status == Open,
       the system shall stay and set load = put(load, slot, load[slot] + 1), pick = slot.
[P-09] Every Pool shall have pick != Slot::C.
[P-04] When Close occurs, the system shall transition to Closed.
|})
  in
  let _, report = json_report [ "lint"; file ] in
  let open J in
  let f = finding_of_kind report "invariant-violation" in
  let witness = f |> member "witness" |> to_list in
  let entry name = List.find (fun e -> e |> member "name" |> to_string = name) witness in
  (* The witness is the pre-state of the step that sets pick to C *)
  Alcotest.(check string) "enum type" "enum" (entry "pick" |> member "type" |> to_string);
  Alcotest.(check bool)
    "enum value" true
    (List.mem (entry "pick" |> member "value" |> to_string) [ "Slot::A"; "Slot::B" ]);
  let load = entry "load" in
  Alcotest.(check string) "total map" "map" (load |> member "type" |> to_string);
  Alcotest.(check (list string))
    "typed keys" [ "enum"; "enum"; "enum" ]
    (load |> member "value" |> to_list
    |> List.map (fun e -> e |> member "key" |> member "type" |> to_string))

let test_enum_targets () =
  let spec = parse_string pool in
  let has what sub text =
    if not (contains_substring ~sub text) then
      Alcotest.failf "%s: expected %S in:\n%s" what sub text
  in
  let model = Model.Ir.of_spec spec in
  let ts = Codegen.Ts.generate model in
  has "TS union" {|export type Slot = "A" | "B" | "C";|} ts;
  has "TS total map" "readonly load: Readonly<Record<Slot, bigint>>" ts;
  has "TS create takes the map" "load: init.load" ts;
  let rs = Codegen.Rust.generate model in
  has "Rust enum" "pub enum Slot {" rs;
  has "Rust total map" "pub load: SlotMap<i64>" rs;
  has "Rust put" "state.load.put(slot, int_add(state.load[slot], 1).clone())" rs;
  let ml = Codegen.Ocaml.generate model in
  has "OCaml module" "module Slot = struct" ml;
  has "OCaml map type" "load : int Slot.map;" ml;
  has "OCaml get" "(Slot.get state.load Slot.A)" ml;
  let md = Reports.Doc.generate_markdown spec in
  has "doc lists enums" "- **`Slot`**: `Slot::A`, `Slot::B`, `Slot::C`" md;
  has "doc keeps the quantifier" "all s: Slot (load[s] <= cap)" md;
  has "viz lists enums" {|"enums":[{"name":"Slot","values":["A","B","C"]}]|}
    (Reports.Viz.generate_html spec)

let test_enum_trace () =
  let spec = parse_string pool in
  let state i ~status ~load ~pick ~emitted =
    Printf.sprintf
      {|{ "#meta": { "index": %d }, "current": { "status": { "tag": "%s" }, "load": %s, "pick": %s, "cap": 2 }, "lastEmitted": { "#set": [ %s ] } }|}
      i status load pick emitted
  in
  let trace states = Printf.sprintf {|{ "states": [ %s ] }|} (String.concat ", " states) in
  let zero = {|{ "A": 0, "B": 0, "C": 0 }|} in
  (* The TS simulator writes enum values as strings, other ITF writers as
     tagged constructors; replay reads both *)
  let ok =
    trace
      [
        state 0 ~status:"Open" ~load:zero ~pick:{|"A"|} ~emitted:"";
        state 1 ~status:"Open" ~load:{|{ "A": 0, "B": 1, "C": 0 }|} ~pick:{|{ "tag": "Slot__B" }|}
          ~emitted:{|{ "tag": "Added" }|};
        state 2 ~status:"Closed" ~load:{|{ "A": 0, "B": 1, "C": 0 }|} ~pick:{|"B"|} ~emitted:"";
      ]
  in
  (match Traces.Trace.verify_trace spec ok with
  | Ok { transitions_checked; _ } -> Alcotest.(check int) "steps" 2 transitions_checked
  | Error vs ->
      Alcotest.failf "unexpected violations: %s"
        (List.map Traces.Trace.string_of_violation vs |> String.concat "; "));
  (match
     Traces.Trace.verify_trace spec
       (trace [ state 0 ~status:"Open" ~load:{|{ "A": 0, "B": 0 }|} ~pick:{|"A"|} ~emitted:"" ])
   with
  | Error [ Traces.Trace.ParseError msg ] when contains_substring ~sub:"lacks key C" msg -> ()
  | _ -> Alcotest.fail "a total map without every key is not a valid trace");
  (match
     Traces.Trace.verify_trace spec
       (trace [ state 0 ~status:"Open" ~load:zero ~pick:{|"D"|} ~emitted:"" ])
   with
  | Error [ Traces.Trace.ParseError msg ]
    when contains_substring ~sub:"not a value of enum Slot" msg ->
      ()
  | _ -> Alcotest.fail "D is not a Slot");
  (* A load of 3 breaks P-01 at key B *)
  match
    Traces.Trace.verify_trace spec
      (trace
         [
           state 0 ~status:"Open" ~load:zero ~pick:{|"A"|} ~emitted:"";
           state 1 ~status:"Open" ~load:{|{ "A": 0, "B": 3, "C": 0 }|} ~pick:{|"B"|}
             ~emitted:{|{ "tag": "Added" }|};
         ])
  with
  | Error vs ->
      Alcotest.(check bool)
        "P-01 violated" true
        (List.exists
           (function Traces.Trace.InvariantViolation { rule_id = "P-01"; _ } -> true | _ -> false)
           vs)
  | Ok _ -> Alcotest.fail "P-01 must fail for a load of 3"

let () =
  Alcotest.run "orthos enum"
    [
      ( "enum",
        [
          Alcotest.test_case "parse and elaborate" `Quick test_enum_parse_and_elaborate;
          Alcotest.test_case "type errors" `Quick test_enum_type_errors;
          Alcotest.test_case "overlap and gap witnesses" `Quick test_enum_overlap_and_gap;
          Alcotest.test_case "paths with total maps" `Quick test_enum_bmc;
          Alcotest.test_case "JSON witness" `Quick test_enum_json;
          Alcotest.test_case "every target" `Quick test_enum_targets;
          Alcotest.test_case "trace replay" `Quick test_enum_trace;
        ] );
    ]
