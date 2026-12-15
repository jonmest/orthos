let parse_string s =
  match Ears.Parse.spec_of_string s with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

let fee_spec_src =
  {|
domain FeeCalc {
  entity FeeCalc { amount: Int, fee: Int, rem: Int }
  states { Idle, Computed }
  initial Idle where amount == 0 and fee == 0 and rem == 0
  terminal Computed
  events { Compute(x: Int) }
  commands { Save }
}

[F-01] Every FeeCalc shall have fee >= 0 and fee <= amount and rem >= 0 and rem < 100.
[F-02] When Compute(x) occurs, if status == Idle and x >= 0,
       the system shall transition to Computed
       and set amount = x, fee = (x * 5) / 100, rem = x % 100
       and emit Save.
|}

let test_lint_proves_linear_mul_div_mod () =
  let spec = parse_string fee_spec_src in
  let res = Lint.Z3_check.lint spec in
  Alcotest.(check bool) "no errors" false (Ears.Finding.has_errors res.findings);
  let level =
    Option.bind res.evidence (fun evs ->
        List.find_map
          (fun (e : Ears.Finding.evidence) ->
            match e.subject with Rule "F-01" -> Some e.level | _ -> None)
          evs)
  in
  match level with
  | Some (Proved _) -> ()
  | _ -> Alcotest.fail "expected F-01 to be proved for all reachable states"

let test_typecheck_rejects_nonlinear_and_div_zero () =
  let bad_mul =
    {|
domain Bad {
  entity Bad { a: Int, b: Int, c: Int }
  states { Open, Done }
  initial Open where a == 0 and b == 0 and c == 0
  terminal Done
  events { Go }
  commands { Save }
}
[B-01] When Go occurs, if status == Open, the system shall transition to Done and set c = a * b and emit Save.
|}
  in
  let errs1 = Ears.Finding.errors (Ears.Typecheck.check (parse_string bad_mul)) in
  Alcotest.(check bool) "rejects a * b" true (errs1 <> []);
  let bad_div_zero =
    {|
domain Bad {
  entity Bad { a: Int, c: Int }
  states { Open, Done }
  initial Open where a == 0 and c == 0
  terminal Done
  events { Go }
  commands { Save }
}
[B-01] When Go occurs, if status == Open, the system shall transition to Done and set c = a / 0 and emit Save.
|}
  in
  let errs2 = Ears.Finding.errors (Ears.Typecheck.check (parse_string bad_div_zero)) in
  Alcotest.(check bool) "rejects a / 0" true (errs2 <> [])

let test_euclidean_div_mod_negative () =
  let src =
    {|
domain Neg {
  entity Neg { q: Int, r: Int }
  states { Idle, Done }
  initial Idle where q == 0 and r == 0
  terminal Done
  events { Div(x: Int) }
  commands { Save }
}
[N-01] When Div(x) occurs, if status == Idle,
       the system shall transition to Done and set q = x / 2, r = x % 2 and emit Save.
|}
  in
  let spec = parse_string src in
  let state = [ ("status", Traces.Trace.VState "Idle"); ("q", VInt 0); ("r", VInt 0) ] in
  match Traces.Trace.eval_step spec ~state ~event:"Div" ~params:[ ("x", VInt (-1)) ] with
  | Ok (Traces.Trace.StepTransitioned { state = st; _ }) ->
      Alcotest.(check bool)
        "-1 / 2 == -1 (Euclidean)" true
        (List.assoc "q" st = Traces.Trace.VInt (-1));
      Alcotest.(check bool) "-1 % 2 == 1 (Euclidean)" true (List.assoc "r" st = Traces.Trace.VInt 1)
  | _ -> Alcotest.fail "expected StepTransitioned"

let test_validate_all_three_targets () =
  let spec = parse_string fee_spec_src in
  let model = Model.Ir.of_spec spec in
  let check name code validator =
    match validator spec code with
    | Ok _ -> ()
    | Error f -> Alcotest.failf "%s failed validation: %s" name (Validate.Equiv.string_of_failure f)
  in
  check "ts" (Codegen.Ts.generate model) (Validate.Equiv.validate_ts ~imported_specs:[]);
  check "rust" (Codegen.Rust.generate model) (Validate.Equiv.validate_rust ~imported_specs:[]);
  check "ocaml" (Codegen.Ocaml.generate model) (Validate.Equiv.validate_ocaml ~imported_specs:[])

let () =
  Alcotest.run "orthos constant mul/div/mod (CORE-03)"
    [
      ( "arith",
        [
          Alcotest.test_case "lint proves linear mul/div/mod" `Quick
            test_lint_proves_linear_mul_div_mod;
          Alcotest.test_case "typecheck rejects non-linear and div-by-zero" `Quick
            test_typecheck_rejects_nonlinear_and_div_zero;
          Alcotest.test_case "Euclidean div/mod on negative ints" `Quick
            test_euclidean_div_mod_negative;
          Alcotest.test_case "translation validation across ts/rust/ocaml" `Quick
            test_validate_all_three_targets;
        ] );
    ]
