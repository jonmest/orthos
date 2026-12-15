(* orthos diff --require equivalent: hand refactors proved equivalent, seeded edits refused with
   a witness, the equivalence map file, the CLI; and the non-inductive
   invariant warning of lint, whose inductive subset equiv rests on *)

module F = Ears.Finding
module J = Yojson.Safe.Util

let read_all path = In_channel.with_open_bin path In_channel.input_all

let parse source =
  match Ears.Parse.spec_of_string source with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error at line %d: %s" e.line e.message

let parse_map source =
  match Ears.Parse.equivalence_of_string source with
  | Ok m -> m
  | Error e -> Alcotest.failf "map parse error at line %d: %s" e.line e.message

let contains text sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length text && (String.sub text i n = sub || go (i + 1)) in
  go 0

(* [source] with each [(before, after)] replaced once: the edit must apply *)
let edit source edits =
  List.fold_left
    (fun s (before, after) ->
      let n = String.length before in
      let rec find i =
        if i + n > String.length s then Alcotest.failf "edit does not apply: %s" before
        else if String.sub s i n = before then i
        else find (i + 1)
      in
      let i = find 0 in
      String.sub s 0 i ^ after ^ String.sub s (i + n) (String.length s - i - n))
    source edits

let escrow = read_all "../examples/escrow/escrow.orthos"
let upload = read_all "equiv/upload.orthos"

let errors (r : Spec_equiv.t) =
  List.filter (fun (i : Spec_equiv.issue) -> i.finding.severity = F.Error) r.issues

let check_equivalent ?map name old_src new_src =
  let r = Spec_equiv.check ?map (parse old_src) (parse new_src) in
  List.iter
    (fun (i : Spec_equiv.issue) ->
      print_endline (F.string_of_kind i.finding.kind ^ ": " ^ i.finding.message))
    r.issues;
  Alcotest.(check bool) (name ^ " is equivalent") true (Spec_equiv.equivalent r);
  Alcotest.(check bool) (name ^ ": the semantic checks ran") false r.skipped;
  r

(* Not equivalent, with a finding of [kind] that has a witness and whose
   message says [says] *)
let check_refused ?map ?(witness = true) name ~kind ~says old_src new_src =
  let r = Spec_equiv.check ?map (parse old_src) (parse new_src) in
  Alcotest.(check bool) (name ^ " is refused") false (Spec_equiv.equivalent r);
  let matching =
    List.filter
      (fun (i : Spec_equiv.issue) -> i.finding.kind = kind && contains i.finding.message says)
      (errors r)
  in
  if matching = [] then
    Alcotest.failf "%s: no %s finding saying %S among: %s" name (F.string_of_kind kind) says
      (String.concat " | " (List.map (fun (i : Spec_equiv.issue) -> i.finding.message) (errors r)));
  if witness then
    Alcotest.(check bool)
      (name ^ " has a witness") true
      (List.exists (fun (i : Spec_equiv.issue) -> i.finding.witness <> None) matching);
  r

(* --- Proved refactors --- *)

let test_identity () =
  let r = check_equivalent "escrow against itself" escrow escrow in
  Alcotest.(check (list string))
    "rests on every invariant"
    [ "ESC-01"; "ESC-02"; "ESC-03"; "ESC-04"; "ESC-05"; "ESC-06" ]
    r.basis;
  Alcotest.(check (list string)) "excludes none" [] r.excluded

let test_redundant_conjunct () =
  ignore
    (check_equivalent "dropping conditions invariants guarantee" escrow
       (read_all "equiv/escrow_trimmed.orthos"))

let test_merge_with_or () =
  ignore
    (check_equivalent "merging two rules with `or`" upload (read_all "equiv/upload_merged.orthos"))

let test_rename_with_map () =
  let map = parse_map (read_all "equiv/upload_renamed.equiv") in
  ignore (check_equivalent ~map "renaming a state" upload (read_all "equiv/upload_renamed.orthos"))

let test_reordered_arithmetic_guard () =
  ignore
    (check_equivalent "reordering a guard's conjuncts" Fixtures.ledger
       (edit Fixtures.ledger
          [ ("total + n <= limit and not (k in holds)", "not (k in holds) and total + n <= limit") ]))

let test_equivalent_where () =
  ignore
    (check_equivalent "an equivalent configuration where" Fixtures.ledger
       (edit Fixtures.ledger [ ("where limit > 0", "where limit >= 1") ]))

(* --- Seeded edits, refused with a witness --- *)

let test_reason_string () =
  let r =
    check_refused "a changed reason" ~kind:F.EquivStepMismatch
      ~says:"\"a refund needs a valid arbitrator\"" escrow
      (edit escrow
         [ ("\"a refund must name a valid arbitrator\"", "\"a refund needs a valid arbitrator\"") ])
  in
  let i = List.hd (errors r) in
  Alcotest.(check (option string)) "on the event" (Some "ResolveRefund") i.finding.about_event;
  Alcotest.(check bool)
    "located in the new spec" true
    (i.side = Spec_equiv.New && i.finding.line <> None)

let test_command_order () =
  ignore
    (check_refused "swapped commands" ~kind:F.EquivStepMismatch
       ~says:"emits ReserveFunds, PersistState" escrow
       (edit escrow
          [
            ( "emit PersistState, ReserveFunds, EmitAuditLog",
              "emit ReserveFunds, PersistState, EmitAuditLog" );
          ]))

let test_weakened_invariant () =
  let r =
    check_refused "a weakened invariant" ~kind:F.EquivRestoreMismatch
      ~says:"the new `restore` accepts" escrow
      (edit escrow [ ("fee >= 0 and fee < amount", "fee >= 0 and fee <= amount") ])
  in
  Alcotest.(check bool)
    "names ESC-02" true
    (List.exists (fun (i : Spec_equiv.issue) -> i.finding.rule_ids = [ "ESC-02" ]) (errors r))

let test_strengthened_invariant () =
  ignore
    (check_refused "a strengthened invariant" ~kind:F.EquivRestoreMismatch
       ~says:"the old `restore` accepts" escrow
       (edit escrow [ ("shall have amount >= 100.", "shall have amount >= 101.") ]))

let test_reordered_lookup () =
  ignore
    (check_refused "`m[k] and k in m`" ~kind:F.EquivUnsafeLookup ~says:"holds[k]" Fixtures.ledger
       (edit Fixtures.ledger [ ("k in holds and holds[k] > 0,", "holds[k] > 0 and k in holds,") ]))

let test_new_arithmetic () =
  ignore
    (check_refused "a new arithmetic term" ~kind:F.EquivNewArithmetic ~says:"approval_code - 1"
       escrow
       (edit escrow
          [
            ( "approval_code > 0,\n         the system shall transition to Released",
              "approval_code - 1 >= 0,\n         the system shall transition to Released" );
          ]))

let test_config_where () =
  ignore
    (check_refused "a changed configuration where" ~kind:F.EquivDeclarationMismatch
       ~says:"`configure` accepts" Fixtures.ledger
       (edit Fixtures.ledger [ ("where limit > 0", "where limit >= 0") ]))

let test_unhandled_became_ignored () =
  ignore
    (check_refused "an unhandled event now ignored" ~kind:F.EquivStepMismatch
       ~says:"the old step leaves it unhandled" escrow
       (edit escrow
          [
            ( "[ESC-21] When",
              "[ESC-24] When Cancel() occurs,\n\
              \         if status == Funded,\n\
              \         the system shall ignore because \"a funded escrow is not cancelled\".\n\n\
               [ESC-21] When" );
          ]))

let test_initial_state () =
  ignore
    (check_refused "a changed initial declaration" ~kind:F.EquivInitialMismatch
       ~says:"the initial declaration" escrow
       (edit escrow
          [
            ( "initial Created where not dispute_open",
              "initial Created where not dispute_open and not kyc_verified" );
          ]))

let test_merge_without_reverse () =
  let r =
    check_refused ~witness:false "a merged state without a reverse clause" ~kind:F.EquivMapInvalid
      ~says:"merges old states" ~map:(parse_map Fixtures.merge_map) Fixtures.toggle
      Fixtures.toggle_merged
  in
  Alcotest.(check bool) "the semantic checks did not run" true r.skipped;
  (* With the reverse clause the map is valid; nothing tells On from Off,
     so the merge is proved *)
  let map = parse_map (Fixtures.merge_map ^ "[EQ-02] reverse On -> On.\n") in
  ignore (check_equivalent ~map "the merged toggle" Fixtures.toggle Fixtures.toggle_merged);
  (* Once Stop tells them apart, it is refused *)
  ignore
    (check_refused "a merge that loses a difference" ~kind:F.EquivStepMismatch ~says:"on Stop" ~map
       (edit Fixtures.toggle
          [
            ( "[T-03] When Stop occurs, if status == On or status == Off,",
              "[T-03] When Stop occurs, if status == On," );
          ])
       Fixtures.toggle_merged)

(* --- Pure functions --- *)

let subscription = read_all "../examples/subscription/subscription.orthos"

let test_pure_functions () =
  ignore (check_equivalent "a spec with pure functions against itself" subscription subscription);
  ignore
    (check_equivalent "a call moved inside an equivalent guard" Fixtures.fee
       (edit Fixtures.fee
          [ ("status == Open and n > 0 and fee(n) > 0", "n > 0 and status == Open and fee(n) > 0") ]));
  ignore
    (check_refused "a call before the condition its requires needs" ~kind:F.EquivUnsafeCall
       ~says:"fee(n)" Fixtures.fee
       (edit Fixtures.fee
          [ ("status == Open and n > 0 and fee(n) > 0", "status == Open and fee(n) > 0 and n > 0") ]));
  ignore
    (check_refused ~witness:false "a changed contract" ~kind:F.EquivDeclarationMismatch
       ~says:"pure function refund" subscription
       (edit subscription
          [
            ("ensures 0 <= result and result <= paid", "ensures 0 <= result and result <= paid + 0");
          ]))

(* --- Declarations and the map file --- *)

let test_declarations () =
  ignore
    (check_refused ~witness:false "a new event" ~kind:F.EquivDeclarationMismatch
       ~says:"adds event Audit" escrow
       (edit escrow [ ("    Cancel\n  }", "    Cancel,\n    Audit\n  }") ]));
  ignore
    (check_refused ~witness:false "a changed temporal rule" ~kind:F.EquivDeclarationMismatch
       ~says:"rule ESC-23" escrow
       (edit escrow
          [ ("only after ReserveFunds is emitted", "only after EmitAuditLog is emitted") ]))

let test_map_errors () =
  let check_map ?(kind = F.EquivMapInvalid) name ~says source =
    ignore
      (check_refused ~witness:false name ~kind ~says ~map:(parse_map source) upload
         (read_all "equiv/upload_renamed.orthos"))
  in
  check_map ~kind:F.UnknownName "an unknown state" ~says:"no state Gone"
    "equivalence Upload\n[EQ-01] Gone -> Deleted.\n";
  check_map "a host value" ~says:"host"
    "equivalence Upload\n\
     [EQ-01] Discarded -> Deleted and set retry_count = host ensures retry_count >= 0.\n";
  (match Ears.Parse.equivalence_of_string "equivalence Upload\n[EQ-01] Discarded => Deleted.\n" with
  | Ok _ -> Alcotest.fail "a malformed map parses"
  | Error _ -> ());
  (* Without a map, a renamed state is a declaration error *)
  let r = Spec_equiv.check (parse upload) (parse (read_all "equiv/upload_renamed.orthos")) in
  Alcotest.(check bool) "refused without the map" false (Spec_equiv.equivalent r)

(* --- The CLI --- *)

let run = Test_util.run

let write_temp content =
  let path = Filename.temp_file "orthos_equiv" ".orthos" in
  Out_channel.with_open_bin path (fun oc -> output_string oc content);
  path

let test_cli () =
  let code, _, err =
    run
      [
        "diff";
        "--require";
        "equivalent";
        "../examples/escrow/escrow.orthos";
        "equiv/escrow_trimmed.orthos";
      ]
  in
  Alcotest.(check int) "equivalent exits 0" 0 code;
  Alcotest.(check bool)
    "says what it rests on" true
    (contains err "from the field types and ESC-01");
  let code, _, _ =
    run
      [
        "diff";
        "--require";
        "equivalent";
        "equiv/upload.orthos";
        "equiv/upload_renamed.orthos";
        "--map";
        "equiv/upload_renamed.equiv";
      ]
  in
  Alcotest.(check int) "the rename with its map exits 0" 0 code;
  let changed =
    write_temp
      (edit escrow [ ("emit PersistState, ReserveFunds", "emit ReserveFunds, PersistState") ])
  in
  let code, out, _ =
    run
      [
        "diff";
        "--require";
        "equivalent";
        "--format";
        "json";
        "../examples/escrow/escrow.orthos";
        changed;
      ]
  in
  Alcotest.(check int) "not equivalent exits 1" 1 code;
  let json = Yojson.Safe.from_string out in
  Alcotest.(check bool) "equivalent is false" false (J.to_bool (J.member "equivalent" json));
  Alcotest.(check bool) "the checks ran" true (J.to_bool (J.member "checked" json));
  let findings = J.to_list (J.member "findings" json) in
  Alcotest.(check bool)
    "reports the step mismatch" true
    (List.exists (fun f -> J.member "kind" f = `String "equiv-step-mismatch") findings);
  Alcotest.(check int) "basis" 6 (List.length (J.to_list (J.member "basis" json)));
  let bad = Filename.temp_file "orthos_equiv" ".equiv" in
  Out_channel.with_open_bin bad (fun oc ->
      output_string oc "equivalence Upload\n[EQ-01] Discarded =>\n");
  let code, _, _ =
    run
      [
        "diff";
        "--require";
        "equivalent";
        "equiv/upload.orthos";
        "equiv/upload_renamed.orthos";
        "--map";
        bad;
      ]
  in
  Alcotest.(check int) "an unparsable map exits 2" 2 code

(* A flag of another mode is refused, never ignored *)
let test_cli_flags_of_another_mode () =
  let escrow = "../examples/escrow/escrow.orthos" in
  List.iter
    (fun (args, flag) ->
      let code, _, err = run (("diff" :: args) @ [ escrow; escrow ]) in
      Alcotest.(check bool) (flag ^ " is refused") true (code <> 0 && contains err flag))
    [
      ([ "--require"; "equivalent"; "--allow-weakening" ], "--allow-weakening");
      ([ "--require"; "refines"; "--map"; escrow ], "--map");
      ([ "--require"; "equivalent"; "--no-stutter" ], "--no-stutter");
      ([ "--map"; escrow ], "--map");
      ([ "--format"; "text" ], "--format text");
    ]

(* --- lint: invariants restore accepts that one step breaks --- *)

let test_non_inductive_warning () =
  let r = Lint.Z3_check.lint ~depth:4 (parse Fixtures.counter) in
  match List.filter (fun (f : F.finding) -> f.kind = F.NonInductiveInvariant) r.findings with
  | [ f ] ->
      Alcotest.(check bool) "a warning" true (f.severity = F.Warning);
      Alcotest.(check (list string))
        "names the invariant and the rule" [ "C-01"; "C-02" ] f.rule_ids;
      Alcotest.(check bool) "has a witness" true (f.witness <> None);
      Alcotest.(check (option string)) "on the event" (Some "Inc") f.about_event;
      (match f.suggestion with
      | Some { invariant; stateable } ->
          Alcotest.(check bool) "stateable" true stateable;
          Alcotest.(check bool) "the strengthening" true (contains invariant "b >= 0")
      | None -> Alcotest.fail "no suggestion");
      Alcotest.(check (list string))
        "equiv rests on none of the invariants" []
        (Lint.Z3_check.inductive_basis (parse Fixtures.counter))
  | fs -> Alcotest.failf "expected one non-inductive-invariant warning, got %d" (List.length fs)

let test_inductive_examples_have_no_warning () =
  let r = Lint.Z3_check.lint ~depth:4 (parse escrow) in
  Alcotest.(check int)
    "escrow" 0
    (List.length (List.filter (fun (f : F.finding) -> f.kind = F.NonInductiveInvariant) r.findings))

let () =
  Alcotest.run "equiv"
    [
      ( "proved",
        [
          Alcotest.test_case "identity" `Quick test_identity;
          Alcotest.test_case "redundant conjunct" `Quick test_redundant_conjunct;
          Alcotest.test_case "merge with or" `Quick test_merge_with_or;
          Alcotest.test_case "rename with a map" `Quick test_rename_with_map;
          Alcotest.test_case "reordered arithmetic guard" `Quick test_reordered_arithmetic_guard;
          Alcotest.test_case "equivalent where" `Quick test_equivalent_where;
        ] );
      ( "refused",
        [
          Alcotest.test_case "reason string" `Quick test_reason_string;
          Alcotest.test_case "command order" `Quick test_command_order;
          Alcotest.test_case "weakened invariant" `Quick test_weakened_invariant;
          Alcotest.test_case "strengthened invariant" `Quick test_strengthened_invariant;
          Alcotest.test_case "reordered lookup" `Quick test_reordered_lookup;
          Alcotest.test_case "new arithmetic" `Quick test_new_arithmetic;
          Alcotest.test_case "config where" `Quick test_config_where;
          Alcotest.test_case "unhandled became ignored" `Quick test_unhandled_became_ignored;
          Alcotest.test_case "initial state" `Quick test_initial_state;
          Alcotest.test_case "merge without reverse" `Quick test_merge_without_reverse;
          Alcotest.test_case "pure functions" `Quick test_pure_functions;
          Alcotest.test_case "declarations" `Quick test_declarations;
          Alcotest.test_case "map errors" `Quick test_map_errors;
        ] );
      ( "cli",
        [
          Alcotest.test_case "exit codes and json" `Quick test_cli;
          Alcotest.test_case "flags of another mode" `Quick test_cli_flags_of_another_mode;
        ] );
      ( "lint",
        [
          Alcotest.test_case "non-inductive invariant" `Quick test_non_inductive_warning;
          Alcotest.test_case "inductive examples" `Quick test_inductive_examples_have_no_warning;
        ] );
    ]
