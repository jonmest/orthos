let orthos_bin = "../bin/main.exe"

let read_file path =
  let ic = open_in path in
  let len = in_channel_length ic in
  let s = really_input_string ic len in
  close_in ic;
  s

let write_file path content =
  let oc = open_out path in
  output_string oc content;
  close_out oc

let run_cmd cmd =
  let ic = Unix.open_process_in (cmd ^ " 2>&1") in
  let buf = Buffer.create 256 in
  (try
     while true do
       Buffer.add_string buf (input_line ic);
       Buffer.add_char buf '\n'
     done
   with End_of_file -> ());
  let st = Unix.close_process_in ic in
  let code = match st with Unix.WEXITED c -> c | _ -> 1 in
  (code, Buffer.contents buf)

let make_tmp_dir prefix =
  let dir = Filename.temp_file prefix "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let test_rust_prop_escrow () =
  let dir = make_tmp_dir "orthos_prop_rs_" in
  let core_rs = Filename.concat dir "escrow.rs" in
  let prop_rs = Filename.concat dir "escrow_prop_test.rs" in
  let cmd =
    Printf.sprintf "%s gen ../examples/escrow/escrow.orthos --target rust --with-tests -o %s"
      orthos_bin core_rs
  in
  let code, out = run_cmd cmd in
  Alcotest.(check int) ("orthos gen rust --with-tests: " ^ out) 0 code;
  Alcotest.(check bool) "prop test emitted" true (Sys.file_exists prop_rs);
  (* Also verify --check passes *)
  let code_chk, out_chk = run_cmd (cmd ^ " --check") in
  Alcotest.(check int) ("orthos gen --check: " ^ out_chk) 0 code_chk;
  (* Compile core as rlib, prop_test as rlib, and run a main driver *)
  let main_rs = Filename.concat dir "driver.rs" in
  write_file main_rs
    "extern crate escrow;\n\
     extern crate escrow_prop_test;\n\
     fn main() {\n\
    \    let init = escrow::create(escrow::EscrowInit {\n\
    \        amount: 500,\n\
    \        fee: 10,\n\
    \        kyc_verified: true,\n\
    \        dispute_open: false,\n\
    \    }).expect(\"valid initial escrow\");\n\
    \    let steps = escrow_prop_test::run_core_property_tests(&init, 20, 40);\n\
    \    assert_eq!(steps, 800);\n\
     }\n";
  let core_rlib = Filename.concat dir "libescrow.rlib" in
  let prop_rlib = Filename.concat dir "libescrow_prop_test.rlib" in
  let bin = Filename.concat dir "driver" in
  let c1, o1 =
    run_cmd
      (Printf.sprintf "rustc --edition 2021 --crate-type lib --crate-name escrow %s -o %s" core_rs
         core_rlib)
  in
  Alcotest.(check int) ("rustc core: " ^ o1) 0 c1;
  let c2, o2 =
    run_cmd
      (Printf.sprintf
         "rustc --edition 2021 --crate-type lib --crate-name escrow_prop_test --extern escrow=%s \
          %s -o %s"
         core_rlib prop_rs prop_rlib)
  in
  Alcotest.(check int) ("rustc prop_test: " ^ o2) 0 c2;
  let c3, o3 =
    run_cmd
      (Printf.sprintf
         "rustc --edition 2021 --extern escrow=%s --extern escrow_prop_test=%s %s -o %s" core_rlib
         prop_rlib main_rs bin)
  in
  Alcotest.(check int) ("rustc driver: " ^ o3) 0 c3;
  let c4, o4 = run_cmd bin in
  Alcotest.(check int) ("run rust prop driver: " ^ o4) 0 c4

let test_ocaml_prop_escrow () =
  let dir = make_tmp_dir "orthos_prop_ml_" in
  let core_ml = Filename.concat dir "escrow.ml" in
  let core_mli = Filename.concat dir "escrow.mli" in
  let prop_ml = Filename.concat dir "escrow_prop_test.ml" in
  let cmd =
    Printf.sprintf "%s gen ../examples/escrow/escrow.orthos --target ocaml --with-tests -o %s"
      orthos_bin core_ml
  in
  let code, out = run_cmd cmd in
  Alcotest.(check int) ("orthos gen ocaml --with-tests: " ^ out) 0 code;
  Alcotest.(check bool) "prop test emitted" true (Sys.file_exists prop_ml);
  let code_chk, out_chk = run_cmd (cmd ^ " --check") in
  Alcotest.(check int) ("orthos gen --check: " ^ out_chk) 0 code_chk;
  let driver_ml = Filename.concat dir "driver.ml" in
  write_file driver_ml
    "let () =\n\
    \  let init =\n\
    \    match Escrow.create ~amount:500 ~fee:10 ~kyc_verified:true ~dispute_open:false with\n\
    \    | Ok s -> s\n\
    \    | Error _ -> failwith \"invalid initial escrow\"\n\
    \  in\n\
    \  let steps = Escrow_prop_test.run_core_property_tests ~seeds:20 ~steps_per_seed:40 init in\n\
    \  assert (steps = 800)\n";
  let bin = Filename.concat dir "driver.exe" in
  let c1, o1 =
    run_cmd
      (Printf.sprintf "ocamlopt -I %s %s %s %s %s -o %s" dir core_mli core_ml prop_ml driver_ml bin)
  in
  Alcotest.(check int) ("ocamlopt compile: " ^ o1) 0 c1;
  let c2, o2 = run_cmd bin in
  Alcotest.(check int) ("run ocaml prop driver: " ^ o2) 0 c2

(* A sub-machine imported under a lowercase alias, used as an event parameter:
   its status type must still be a valid module path in OCaml and an upper
   camel case enum in Rust *)
let test_lowercase_alias () =
  let dir = make_tmp_dir "orthos_prop_alias_" in
  let file name = Filename.concat dir name in
  write_file (file "child.orthos")
    {|domain Ship {
  entity Ship { n: Int }
  states { Packed, Sent }
  initial Packed where n == 0
  terminal Sent
  events { Send }
  commands { }
}

[S-01] When Send occurs, if status == Packed, the system shall transition to Sent.
|};
  write_file (file "order.orthos")
    {|import "./child.orthos" as ship

domain Order {
  entity Order { parcels: Map<String, ship> }
  states { Open, Done }
  initial Open
  terminal Done
  events { Mark(id: String, target: ship), Finish }
  commands { }
}

[O-01] When Mark(id, target) occurs, if status == Open,
       the system shall stay and set parcels = set_status(parcels, id, ship::Packed).
[O-02] When Finish occurs, if status == Open,
       the system shall transition to Done.
|};
  let gen target out =
    let code, out =
      run_cmd
        (Printf.sprintf "%s gen %s --target %s --with-tests -o %s" orthos_bin (file "order.orthos")
           target (file out))
    in
    Alcotest.(check int) ("gen " ^ target ^ ": " ^ out) 0 code
  in
  gen "ocaml" "order.ml";
  let code, out =
    run_cmd
      (Printf.sprintf
         "cd %s && ocamlfind ocamlopt -package str -c order.mli order.ml order_prop_test.ml" dir)
  in
  Alcotest.(check int) ("ocamlopt: " ^ out) 0 code;
  gen "rust" "order.rs";
  let code, out =
    run_cmd
      (Printf.sprintf
         "cd %s && rustc --edition 2021 --crate-type lib --crate-name order -D warnings order.rs \
          -o liborder.rlib && rustc --edition 2021 --crate-type lib --extern order=liborder.rlib \
          order_prop_test.rs -o libprop.rlib"
         dir)
  in
  Alcotest.(check int) ("rustc: " ^ out) 0 code

let test_standalone_targets () =
  let dir = make_tmp_dir "orthos_prop_standalone_" in
  let rs_out = Filename.concat dir "sub_prop.rs" in
  let ml_out = Filename.concat dir "sub_prop.ml" in
  let c1, o1 =
    run_cmd
      (Printf.sprintf "%s gen ../examples/subscription/subscription.orthos --target rust-test -o %s"
         orthos_bin rs_out)
  in
  Alcotest.(check int) ("rust-test target: " ^ o1) 0 c1;
  let rs = read_file rs_out in
  Alcotest.(check bool)
    "rust-test checks fn contract" true
    (try
       ignore (Str.search_forward (Str.regexp_string "check_refund_contract") rs 0);
       true
     with Not_found -> false);
  let c2, o2 =
    run_cmd
      (Printf.sprintf
         "%s gen ../examples/subscription/subscription.orthos --target ocaml-test -o %s" orthos_bin
         ml_out)
  in
  Alcotest.(check int) ("ocaml-test target: " ^ o2) 0 c2;
  let ml = read_file ml_out in
  Alcotest.(check bool)
    "ocaml-test checks fn contract" true
    (try
       ignore (Str.search_forward (Str.regexp_string "check_refund_contract") ml 0);
       true
     with Not_found -> false)

let () =
  Alcotest.run "prop_targets"
    [
      ( "CORE-05",
        [
          Alcotest.test_case "rust property tests compile and run (escrow)" `Slow
            test_rust_prop_escrow;
          Alcotest.test_case "ocaml property tests compile and run (escrow)" `Slow
            test_ocaml_prop_escrow;
          Alcotest.test_case "a lowercase import alias compiles" `Slow test_lowercase_alias;
          Alcotest.test_case "standalone rust-test and ocaml-test targets" `Quick
            test_standalone_targets;
        ] );
    ]
