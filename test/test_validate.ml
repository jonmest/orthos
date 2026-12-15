let load_spec path =
  let src = In_channel.with_open_bin path In_channel.input_all in
  match Ears.Parse.spec_of_string src with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error in %s: %s" path (Ears.Parse.string_of_error ~file:path e)

let replace_once ~before ~after s =
  match Str.bounded_full_split (Str.regexp_string before) s 2 with
  | [ Str.Text a; Str.Delim _; Str.Text b ] -> a ^ after ^ b
  | _ -> Alcotest.failf "pattern %S not found in generated TS" before

let validate_all_targets full_path () =
  let file = Filename.basename full_path in
  let dir = Filename.dirname full_path in
  let spec = load_spec full_path in
  let imported_specs =
    List.map
      (fun (imp : Ears.Ast.import_decl) ->
        (imp.import_alias, load_spec (Filename.concat dir imp.import_path)))
      spec.imports
  in
  let model = Model.Ir.of_spec ~imported_specs spec in
  let check_target name gen validate =
    let code = gen model in
    match validate spec code with
    | Ok { Validate.Equiv.events_checked; branches_checked } ->
        Alcotest.(check bool)
          (Printf.sprintf "%s (%s): checked >= 1 event" file name)
          true (events_checked >= 1);
        Alcotest.(check bool)
          (Printf.sprintf "%s (%s): checked >= 1 branch" file name)
          true (branches_checked >= 1)
    | Error f ->
        Alcotest.failf "%s (%s) failed validation: %s" file name
          (Validate.Equiv.string_of_failure f)
  in
  check_target "ts" (fun m -> Codegen.Ts.generate m) (Validate.Equiv.validate_ts ~imported_specs);
  check_target "rust"
    (fun m -> Codegen.Rust.generate m)
    (Validate.Equiv.validate_rust ~imported_specs);
  check_target "ocaml"
    (fun m -> Codegen.Ocaml.generate m)
    (Validate.Equiv.validate_ocaml ~imported_specs)

let validate_example_all_targets rel_path = validate_all_targets ("../examples/" ^ rel_path)

let test_mutation_rust_guard () =
  let spec = load_spec "../examples/subscription/subscription.orthos" in
  let rs = Codegen.Rust.generate (Model.Ir.of_spec spec) in
  let mutated =
    replace_once ~before:"state.used_days < state.period_days"
      ~after:"state.used_days <= state.period_days" rs
  in
  match Validate.Equiv.validate_rust spec mutated with
  | Ok _ -> Alcotest.fail "expected Rust guard mutation to be caught"
  | Error (Validate.Equiv.Divergence { event = "UseDay"; witness = Some _; _ }) -> ()
  | Error other ->
      Alcotest.failf "expected Rust Divergence on UseDay, got: %s"
        (Validate.Equiv.string_of_failure other)

let test_mutation_ocaml_update () =
  let spec = load_spec "../examples/subscription/subscription.orthos" in
  let ml = Codegen.Ocaml.generate (Model.Ir.of_spec spec) in
  let mutated = replace_once ~before:"state.used_days +! 1" ~after:"state.used_days +! 2" ml in
  match Validate.Equiv.validate_ocaml spec mutated with
  | Ok _ -> Alcotest.fail "expected OCaml update mutation to be caught"
  | Error (Validate.Equiv.Divergence { event = "UseDay"; aspect; witness = Some _ }) ->
      Alcotest.(check bool) "mentions next-state" true (Test_util.contains "next-state" aspect)
  | Error other ->
      Alcotest.failf "expected OCaml next-state Divergence, got: %s"
        (Validate.Equiv.string_of_failure other)

let test_mutation_guard_operator () =
  let spec = load_spec "../examples/subscription/subscription.orthos" in
  let ts = Codegen.Ts.generate (Model.Ir.of_spec spec) in
  let mutated =
    replace_once ~before:"state.used_days < state.period_days"
      ~after:"state.used_days <= state.period_days" ts
  in
  match Validate.Equiv.validate_ts spec mutated with
  | Ok _ -> Alcotest.fail "expected guard mutation (< -> <=) to be caught"
  | Error (Validate.Equiv.Divergence { event = "UseDay"; witness = Some _; _ }) -> ()
  | Error other ->
      Alcotest.failf "expected Divergence on UseDay with witness, got: %s"
        (Validate.Equiv.string_of_failure other)

let test_mutation_field_update () =
  let spec = load_spec "../examples/subscription/subscription.orthos" in
  let ts = Codegen.Ts.generate (Model.Ir.of_spec spec) in
  let mutated = replace_once ~before:"state.used_days + 1n" ~after:"state.used_days + 2n" ts in
  match Validate.Equiv.validate_ts spec mutated with
  | Ok _ -> Alcotest.fail "expected field update mutation (+1 -> +2) to be caught"
  | Error (Validate.Equiv.Divergence { event = "UseDay"; aspect; witness = Some _ }) ->
      Alcotest.(check bool) "mentions next-state" true (Test_util.contains "next-state" aspect)
  | Error other ->
      Alcotest.failf "expected next-state Divergence, got: %s"
        (Validate.Equiv.string_of_failure other)

let test_mutation_target_state () =
  let spec = load_spec "../examples/escrow/escrow.orthos" in
  let ts = Codegen.Ts.generate (Model.Ir.of_spec spec) in
  let mutated =
    replace_once ~before:"const nextState: EscrowState = { ...state, tag: \"Funded\" };"
      ~after:"const nextState: EscrowState = { ...state, tag: \"Cancelled\" };" ts
  in
  match Validate.Equiv.validate_ts spec mutated with
  | Ok _ -> Alcotest.fail "expected target state mutation to be caught"
  | Error (Validate.Equiv.Divergence { event = "Fund"; aspect; _ }) ->
      Alcotest.(check bool) "mentions next-state" true (Test_util.contains "next-state" aspect)
  | Error other ->
      Alcotest.failf "expected next-state Divergence, got: %s"
        (Validate.Equiv.string_of_failure other)

let test_mutation_command_tag () =
  let spec = load_spec "../examples/escrow/escrow.orthos" in
  let ts = Codegen.Ts.generate (Model.Ir.of_spec spec) in
  let mutated =
    replace_once ~before:"{ tag: \"ReserveFunds\" }" ~after:"{ tag: \"TransferToSeller\" }" ts
  in
  match Validate.Equiv.validate_ts spec mutated with
  | Ok _ -> Alcotest.fail "expected command tag mutation to be caught"
  | Error (Validate.Equiv.Structural_mismatch msg) ->
      Alcotest.(check bool) "mentions ReserveFunds" true (Test_util.contains "ReserveFunds" msg)
  | Error other ->
      Alcotest.failf "expected Structural_mismatch, got: %s"
        (Validate.Equiv.string_of_failure other)

let test_mutation_command_arg () =
  let spec = load_spec "../examples/subscription/subscription.orthos" in
  let ts = Codegen.Ts.generate (Model.Ir.of_spec spec) in
  let mutated =
    replace_once
      ~before:"amount: checkedRefund(fns, state.paid, state.used_days, state.period_days),"
      ~after:"amount: 0n," ts
  in
  match Validate.Equiv.validate_ts spec mutated with
  | Ok _ -> Alcotest.fail "expected command arg mutation to be caught"
  | Error (Validate.Equiv.Divergence { event = "Settle"; aspect; _ }) ->
      Alcotest.(check bool) "mentions PayOut" true (Test_util.contains "PayOut" aspect)
  | Error other ->
      Alcotest.failf "expected PayOut Divergence, got: %s" (Validate.Equiv.string_of_failure other)

let test_cli_gen_validate () =
  let out = Filename.temp_file "orthos_gen_val_" ".ts" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove out with Sys_error _ -> ())
    (fun () ->
      let args =
        [|
          "../bin/main.exe";
          "gen";
          "../examples/escrow/escrow.orthos";
          "--target";
          "ts";
          "--validate";
          "-o";
          out;
        |]
      in
      let ic, oc, ec = Unix.open_process_args_full "../bin/main.exe" args (Unix.environment ()) in
      close_out oc;
      let stdout_s = In_channel.input_all ic in
      let stderr_s = In_channel.input_all ec in
      match Unix.close_process_full (ic, oc, ec) with
      | Unix.WEXITED 0 ->
          Alcotest.(check bool)
            "prints validation OK" true
            (Test_util.contains "translation validation proved" (stdout_s ^ stderr_s))
      | _ -> Alcotest.failf "orthos gen --validate failed:\n%s\n%s" stdout_s stderr_s)

let () =
  Alcotest.run "orthos translation validation"
    [
      ( "examples",
        [
          Alcotest.test_case "escrow (ts/rust/ocaml)" `Quick
            (validate_example_all_targets "escrow/escrow.orthos");
          Alcotest.test_case "payment (state-scoped payloads)" `Quick
            (validate_example_all_targets "payment/payment.orthos");
          Alcotest.test_case "subscription (pure fn)" `Quick
            (validate_example_all_targets "subscription/subscription.orthos");
          Alcotest.test_case "channels (enum maps)" `Quick
            (validate_all_targets "fixtures/channels.orthos");
          Alcotest.test_case "order_saga (sets + imports)" `Quick
            (validate_example_all_targets "order_saga/order_saga.orthos");
          Alcotest.test_case "shipment (range types)" `Quick
            (validate_example_all_targets "order_saga/shipment.orthos");
        ] );
      ( "mutations",
        [
          Alcotest.test_case "TS guard operator flip (< -> <=)" `Quick test_mutation_guard_operator;
          Alcotest.test_case "TS field update (+1 -> +2)" `Quick test_mutation_field_update;
          Alcotest.test_case "TS target state swap" `Quick test_mutation_target_state;
          Alcotest.test_case "TS command tag swap" `Quick test_mutation_command_tag;
          Alcotest.test_case "TS command arg mutation" `Quick test_mutation_command_arg;
          Alcotest.test_case "Rust guard operator flip" `Quick test_mutation_rust_guard;
          Alcotest.test_case "OCaml field update (+1 -> +2)" `Quick test_mutation_ocaml_update;
        ] );
      ( "cli",
        [ Alcotest.test_case "orthos gen --target ts --validate" `Quick test_cli_gen_validate ] );
    ]
