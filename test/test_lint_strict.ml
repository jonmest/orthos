(* [orthos lint --require-proof]: bounded evidence is a note by default and an
   error under the flag, so a proof cannot quietly regress to "model-checked to
   depth k" when the solver is capped. *)

let bounded_src =
  {|
domain Counter {
  entity Counter { x: Int, y: Int }
  states { Running, Done }
  initial Running where x == 0 and y == 0
  terminal Done
  events { Inc, Finish }
  commands { Save }
}

[CNT-01] Every Counter shall have y >= 0.
[CNT-02] When Inc occurs, if status == Running,
         the system shall stay and set x = x + 1, y = y + x.
[CNT-03] When Finish occurs, if status == Running,
         the system shall transition to Done and emit Save.
|}

(* No proof budget: CNT-01 is not inductive, so it stays bounded. *)
let capped = [ "lint"; "--proof-budget"; "0"; "--proof-timeout"; "0" ]

let test_require_proof_gate () =
  let spec = Test_util.temp_spec bounded_src in
  let run extra = Test_util.run (capped @ extra @ [ spec ]) in
  let code, _, err = run [] in
  Alcotest.(check int) "bounded evidence passes by default" 0 code;
  Alcotest.(check bool) "default run says bounded" true (Test_util.contains "only" err);
  let code, _, err = run [ "--require-proof" ] in
  Alcotest.(check int) "--require-proof rejects bounded evidence" 1 code;
  Alcotest.(check bool) "error explains the flag" true (Test_util.contains "--require-proof" err)

let () =
  Alcotest.run "orthos lint strict"
    [
      ( "require-proof",
        [
          Alcotest.test_case "bounded evidence is an error only with --require-proof" `Quick
            test_require_proof_gate;
        ] );
    ]
