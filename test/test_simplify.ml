let parse s =
  match Ears.Parse.spec_of_string s with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse failed: %s" e.message

let test_drop_conjunct () =
  let src =
    {|domain Redundant {
  entity Counter { x: Int }
  states { Open, Closed }
  initial Open where x == 0
  terminal Closed
  events { Inc, Close }
  commands {}
}
[R-01] Every Counter shall have x >= 0.
[R-02] When Inc occurs, if status == Open and x >= 0, the system shall stay in Open and set x = x + 1.
[R-03] When Close occurs, if status == Open, the system shall transition to Closed.
|}
  in
  let spec = parse src in
  let rep = Spec_equiv.Simplify.analyze spec in
  let drops =
    List.filter (fun (s : Spec_equiv.Simplify.suggestion) -> s.kind = Drop_conjunct) rep.suggestions
  in
  Alcotest.(check bool) "found redundant conjunct x >= 0" true (drops <> []);
  match Spec_equiv.Simplify.apply_safe ~source:src spec with
  | Error msg -> Alcotest.failf "apply_safe failed: %s" msg
  | Ok (new_src, applied) ->
      Alcotest.(check bool) "applied at least 1 suggestion" true (applied <> []);
      let new_spec = parse new_src in
      let eq = Spec_equiv.check spec new_spec in
      Alcotest.(check bool) "rewritten spec proved equivalent" true (Spec_equiv.equivalent eq)

let test_group_states () =
  let src =
    {|domain Grouping {
  entity Job { retries: Int }
  states { Pending, Running, Cancelled }
  initial Pending where retries == 0
  terminal Cancelled
  events { Start, Cancel }
  commands {}
}
[G-01] Every Job shall have retries >= 0.
[G-02] When Start occurs, if status == Pending, the system shall transition to Running.
[G-03] When Cancel occurs, if status == Pending, the system shall transition to Cancelled.
[G-04] When Cancel occurs, if status == Running, the system shall transition to Cancelled.
|}
  in
  let spec = parse src in
  let rep = Spec_equiv.Simplify.analyze spec in
  let grouped =
    List.filter (fun (s : Spec_equiv.Simplify.suggestion) -> s.kind = Group_states) rep.suggestions
  in
  Alcotest.(check int) "1 state-grouping suggestion" 1 (List.length grouped);
  let s = List.hd grouped in
  Alcotest.(check (list string)) "merges G-03 and G-04" [ "G-03"; "G-04" ] s.rule_ids;
  match Spec_equiv.Simplify.apply_safe ~bump:true ~source:src spec with
  | Error msg -> Alcotest.failf "apply_safe failed: %s" msg
  | Ok (new_src, applied) ->
      Alcotest.(check int) "1 applied" 1 (List.length applied);
      let new_spec = parse new_src in
      Alcotest.(check int) "version bumped to 2" 2 new_spec.version;
      let eq = Spec_equiv.check spec new_spec in
      Alcotest.(check bool) "grouped spec proved equivalent" true (Spec_equiv.equivalent eq)

let test_merge_states_proposal () =
  let src =
    {|domain Twins {
  entity Box { n: Int }
  states { ReadyA, ReadyB, Done }
  initial ReadyA where n == 0
  terminal Done
  events { Finish }
  commands {}
}
[T-01] Every Box shall have n >= 0.
[T-02] When Finish occurs, if status == ReadyA, the system shall transition to Done.
[T-03] When Finish occurs, if status == ReadyB, the system shall transition to Done.
|}
  in
  let spec = parse src in
  let rep = Spec_equiv.Simplify.analyze spec in
  let state_merges =
    List.filter (fun (s : Spec_equiv.Simplify.suggestion) -> s.kind = Merge_states) rep.suggestions
  in
  Alcotest.(check int) "proposes merging ReadyA and ReadyB" 1 (List.length state_merges);
  Alcotest.(check (list string))
    "states in proposal" [ "ReadyA"; "ReadyB" ] (List.hd state_merges).states;
  Alcotest.(check bool)
    "distinctions explain Done vs ReadyA" true
    (List.exists
       (fun (d : Spec_equiv.Simplify.state_distinction) ->
         (d.state_a = "Done" && d.state_b = "ReadyA") || (d.state_a = "ReadyA" && d.state_b = "Done"))
       rep.state_distinctions)

let test_merge_states_z3_semantic () =
  let src =
    {|domain SemanticTwins {
  entity Box { n: Int }
  states { ReadyA, ReadyB, Done }
  initial ReadyA where n == 1
  terminal Done
  events { Finish }
  commands {}
}
[T-01] Every Box shall have n >= 0.
[T-02] When Finish occurs, if status == ReadyA and n > 0, the system shall transition to Done.
[T-03] When Finish occurs, if status == ReadyB and n >= 1, the system shall transition to Done.
|}
  in
  let spec = parse src in
  let rep = Spec_equiv.Simplify.analyze spec in
  let state_merges =
    List.filter (fun (s : Spec_equiv.Simplify.suggestion) -> s.kind = Merge_states) rep.suggestions
  in
  Alcotest.(check int)
    "Z3 proves n > 0 <=> n >= 1 and merges ReadyA, ReadyB" 1 (List.length state_merges);
  Alcotest.(check (list string))
    "merged states" [ "ReadyA"; "ReadyB" ] (List.hd state_merges).states

let test_cli_simplify () =
  let tmp = Filename.temp_file "orthos_simplify_" ".orthos" in
  let oc = open_out tmp in
  output_string oc
    {|domain CliSimp {
  entity E { x: Int }
  states { A, B }
  initial A where x == 0
  terminal B
  events { Go }
  commands {}
}
[C-01] Every E shall have x >= 0.
[C-02] When Go occurs, if status == A and x >= 0, the system shall transition to B.
|};
  close_out oc;
  let code =
    Sys.command
      (Printf.sprintf "../bin/main.exe harden --only simplify --format json %s >/dev/null 2>&1" tmp)
  in
  Alcotest.(check int) "orthos harden --only simplify --format json exits 0" 0 code;
  let code2 =
    Sys.command
      (Printf.sprintf
         "../bin/main.exe harden --only simplify --apply-safe --bump %s >/dev/null 2>&1" tmp)
  in
  Alcotest.(check int) "orthos harden --only simplify --apply-safe --bump exits 0" 0 code2

let () =
  Alcotest.run "simplify"
    [
      ( "SIMPLIFY-01",
        [
          Alcotest.test_case "§4 drop redundant conjunct" `Quick test_drop_conjunct;
          Alcotest.test_case "§5 group shared transitions" `Quick test_group_states;
          Alcotest.test_case "§7 merge indistinguishable states proposal" `Quick
            test_merge_states_proposal;
          Alcotest.test_case "§7 Z3 semantic guard equivalence + draft migration" `Quick
            test_merge_states_z3_semantic;
          Alcotest.test_case "CLI orthos harden --only simplify" `Quick test_cli_simplify;
        ] );
    ]
