open Ears.Ast
open Ears.Finding
open Lint.Z3_check
open Test_util

let test_parse_error_location () =
  let src =
    {|
domain Payment {
  entity Payment { amount: Int }
  states { Pending }
  initial Pending
  events { }
  commands { }
}

[POL-01] Every Payment shall have amount >.
|}
  in
  (match Ears.Parse.spec_of_string src with
  | Ok _ -> Alcotest.fail "expected a syntax error"
  | Error e ->
      Alcotest.(check string)
        "message" {|spec.orthos:10:43: syntax error at "."|}
        (Ears.Parse.string_of_error ~file:"spec.orthos" e));
  match Ears.Parse.spec_of_string "domain D {\n  entity D { x: Int $\n" with
  | Ok _ -> Alcotest.fail "expected a lexer error"
  | Error e -> Alcotest.(check (pair int int)) "lexer error position" (2, 21) (e.line, e.col)

let test_rule_line_numbers () =
  let spec = parse_string escrow_spec_src in
  Alcotest.(check (list int))
    "rule lines" [ 21; 22; 23; 24; 28 ]
    (List.map (fun (r : rule) -> r.line) spec.rules)

let test_implies_and_bool_set () =
  let src =
    {|domain Access {
  entity Access {
    req_export: Bool,
    first_party: Bool,
    certified: Bool,
    has_export: Bool,
    critical: Bool,
    dismissible: Bool
  }
  states { Pending, Active }
  initial Pending where not has_export and not critical and not dismissible
  events {
    Evaluate(req: Bool, fp: Bool, cert: Bool, crit: Bool, dism: Bool)
  }
  commands {
    PersistState persists,
    Audit(ok: Bool)
  }
}

[AC-01] Every Access shall have critical implies not dismissible.
[AC-02] Every Access shall have has_export implies (req_export and (first_party or certified)).
[AC-03] When Evaluate(req, fp, cert, crit, dism) occurs,
        if crit implies not dism,
        the system shall transition to Active
        and set req_export = req,
                first_party = fp,
                certified = cert,
                has_export = req and (fp or cert),
                critical = crit,
                dismissible = dism
        and emit PersistState, Audit(req and (fp or cert)).
[AC-04] When Evaluate(req, fp, cert, crit, dism) occurs,
        if not (crit implies not dism),
        the system shall reject with "critical access cannot be dismissible".
|}
  in
  let spec = parse_string src in
  expect_no_findings (typecheck src);
  expect_no_findings (check_spec spec);
  (* Precedence and roundtrip printing *)
  let inv1 =
    match (List.hd spec.rules).kind with
    | Ubiquitous { predicate; _ } -> string_of_expr predicate
    | _ -> Alcotest.fail "AC-01 is Ubiquitous"
  in
  Alcotest.(check string) "prints implies" "critical implies not dismissible" inv1;
  (* Type error on non-Bool operand *)
  let bad =
    {|domain Bad {
  entity Bad { n: Int }
  states { S }
  initial S where n == 0
  events { }
  commands { }
}
[B-01] Every Bad shall have n implies n == 0.
|}
  in
  Alcotest.(check bool)
    "non-Bool implies rejected" true
    (List.exists (fun f -> f.kind = TypeMismatch) (type_errors bad));
  (* Codegen + Z3 translation validation across TS, Rust, OCaml *)
  let model = Model.Ir.of_spec spec in
  let ts = Codegen.Ts.generate model in
  let rs = Codegen.Rust.generate model in
  let ml = Codegen.Ocaml.generate model in
  List.iter
    (fun (name, res) ->
      match res with
      | Ok _ -> ()
      | Error f ->
          Alcotest.failf "%s validation failed: %s" name (Validate.Equiv.string_of_failure f))
    [
      ("ts", Validate.Equiv.validate_ts spec ts);
      ("rust", Validate.Equiv.validate_rust spec rs);
      ("ocaml", Validate.Equiv.validate_ocaml spec ml);
    ]

let test_otherwise_rules () =
  let src =
    {|domain Parcel {
  entity Parcel { weight: Int }
  states { Draft { label: String }, Shipped }
  initial Draft where weight == 0 and label == ""
  terminal Shipped
  events { SetLabel(text: String), Ship(w: Int) }
  commands { PersistState persists }
}

[P-01] Every Parcel shall have weight >= 0.
[P-02] When SetLabel(text) occurs, if status == Draft and text != "",
       the system shall stay and set label = text and emit PersistState.
[P-03] When SetLabel(text) occurs, otherwise,
       the system shall reject with "cannot set label".
[P-04] When Ship(w) occurs, if status == Draft and label != "" and w > 0 and w <= 100,
       the system shall transition to Shipped and set weight = w and emit PersistState.
[P-05] When Ship(w) occurs, if w <= 0, otherwise,
       the system shall reject with "weight must be positive".
[P-06] When Ship(w) occurs, if status == Shipped, otherwise,
       the system shall ignore because "already shipped".
[P-07] When Ship(w) occurs, otherwise,
       the system shall reject with "cannot ship".
|}
  in
  let spec = parse_string src in
  expect_no_findings (typecheck src);
  expect_no_findings (check_spec spec);
  (* Codegen + Z3 translation validation across TS, Rust, OCaml *)
  let model = Model.Ir.of_spec spec in
  let ts = Codegen.Ts.generate model in
  let rs = Codegen.Rust.generate model in
  let ml = Codegen.Ocaml.generate model in
  List.iter
    (fun (name, res) ->
      match res with
      | Ok _ -> ()
      | Error f ->
          Alcotest.failf "%s validation failed: %s" name (Validate.Equiv.string_of_failure f))
    [
      ("ts", Validate.Equiv.validate_ts spec ts);
      ("rust", Validate.Equiv.validate_rust spec rs);
      ("ocaml", Validate.Equiv.validate_ocaml spec ml);
    ];
  (* `otherwise` on a transition is a syntax error *)
  let bad_transition =
    {|domain Bad {
  entity Bad {}
  states { A, B }
  initial A
  events { Go }
  commands {}
}
[B-01] When Go occurs, otherwise, the system shall transition to B.
|}
  in
  (match Ears.Parse.spec_of_string bad_transition with
  | Error e ->
      Alcotest.(check bool)
        "rejects otherwise on transition" true
        (contains_substring ~sub:"reject or ignore" e.message)
  | Ok _ -> Alcotest.fail "otherwise on transition must fail to parse");
  (* An unreachable otherwise (everything already covered) is caught as dead *)
  let dead_otherwise =
    {|domain Dead {
  entity Dead { n: Int }
  states { A }
  initial A where n == 0
  events { Ping(x: Int) }
  commands {}
}
[D-01] When Ping(x) occurs, if x >= 0, the system shall stay and set n = x.
[D-02] When Ping(x) occurs, if x < 0, the system shall reject with "neg".
[D-03] When Ping(x) occurs, otherwise, the system shall ignore because "unreachable".
|}
  in
  let fs = check_spec (parse_string dead_otherwise) in
  Alcotest.(check bool)
    "unreachable otherwise flagged" true
    (List.exists (fun f -> f.kind = DeadTransition && List.mem "D-03" f.rule_ids) fs)

let test_record_types () =
  let src =
    {|domain Remote {
  record Build { id: String, contract: Int, sdk: Int }
  entity Remote { build: Build, prev: Build, has_prev: Bool }
  states { Dark, Active }
  initial Dark where build == Build { id: "", contract: 0, sdk: 0 }
                 and prev == Build { id: "", contract: 0, sdk: 0 }
                 and not has_prev
  events { Publish(next: Build), PatchSdk(new_sdk: Int), Rollback }
  commands { PersistState persists, Deploy(b: Build) }
  define valid(b: Build) = b.id != "" and b.contract >= 1 and b.sdk >= 1
}

[R-01] Every Remote shall have has_prev implies valid(prev).
[R-02] While in Active, Remote shall have valid(build).
[R-03] When Publish(next) occurs, if status == Dark and valid(next),
       the system shall transition to Active
       and set build = next
       and emit PersistState, Deploy(next).
[R-04] When Publish(next) occurs, if status == Active and valid(next),
       the system shall stay
       and set prev = build, build = next, has_prev = true
       and emit PersistState, Deploy(next).
[R-05] When Publish(next) occurs, otherwise,
       the system shall reject with "invalid build".
[R-06] When PatchSdk(new_sdk) occurs, if status == Active and new_sdk >= 1,
       the system shall stay
       and set build.sdk = new_sdk
       and emit PersistState, Deploy(build).
[R-07] When PatchSdk(new_sdk) occurs, otherwise,
       the system shall reject with "invalid sdk".
[R-08] When Rollback occurs, if status == Active and has_prev,
       the system shall stay
       and set build = prev, has_prev = false
       and emit PersistState, Deploy(prev).
[R-09] When Rollback occurs, otherwise,
       the system shall reject with "nothing to roll back".
|}
  in
  let spec = parse_string src in
  expect_no_findings (typecheck src);
  expect_no_findings (check_spec spec);
  (* Codegen + Z3 translation validation across TS, Rust, OCaml *)
  let model = Model.Ir.of_spec spec in
  let ts = Codegen.Ts.generate model in
  let rs = Codegen.Rust.generate model in
  let ml = Codegen.Ocaml.generate model in
  List.iter
    (fun (name, res) ->
      match res with
      | Ok _ -> ()
      | Error f ->
          Alcotest.failf "%s validation failed: %s" name (Validate.Equiv.string_of_failure f))
    [
      ("ts", Validate.Equiv.validate_ts spec ts);
      ("rust", Validate.Equiv.validate_rust spec rs);
      ("ocaml", Validate.Equiv.validate_ocaml spec ml);
    ];
  (* Type errors: unknown record field, missing literal field, record inside Set *)
  let bad_field =
    {|domain Bad {
  record Build { sdk: Int }
  entity Bad { b: Build }
  states { S }
  initial S where b.nope == 0
  events {}
  commands {}
}
|}
  in
  Alcotest.(check bool)
    "unknown record field caught" true
    (List.exists
       (fun f -> f.kind = UnknownName && contains_substring ~sub:"no field nope" f.message)
       (type_errors bad_field));
  let bad_lit =
    {|domain Bad {
  record Build { id: String, sdk: Int }
  entity Bad { b: Build }
  states { S }
  initial S where b == Build { id: "a" }
  events {}
  commands {}
}
|}
  in
  Alcotest.(check bool)
    "missing record literal field caught" true
    (List.exists
       (fun f ->
         f.kind = MissingStateField && contains_substring ~sub:"missing field sdk" f.message)
       (type_errors bad_lit))

let () =
  Alcotest.run "orthos syntax"
    [
      ( "ergonomics",
        [
          Alcotest.test_case "implies operator and Bool RHS on set" `Quick test_implies_and_bool_set;
          Alcotest.test_case "otherwise reject and ignore rules (F-04)" `Quick test_otherwise_rules;
          Alcotest.test_case "desugared record types (F-22)" `Quick test_record_types;
        ] );
      ( "parse",
        [
          Alcotest.test_case "parse error location" `Quick test_parse_error_location;
          Alcotest.test_case "rule line numbers" `Quick test_rule_line_numbers;
        ] );
    ]
