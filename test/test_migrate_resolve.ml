(* PERSIST-01: frozen versions, migration files and their resolution *)

open Test_util
module F = Ears.Finding
module M = Ears.Migration_ast
module P = Ears.Migration_plan
open Migrate_util

let test_parse () =
  let m =
    match Ears.Parse.migration_of_file (fixture "split.migrate") with
    | Ok m -> m
    | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:"split.migrate" e)
  in
  Alcotest.(check string) "name" "Shipment" m.name;
  Alcotest.(check string) "from" "versions/shipment@1.orthos" m.from_path;
  Alcotest.(check string) "to" "shipment.orthos" m.to_path;
  Alcotest.(check (list string))
    "ids" [ "MIG-01"; "MIG-02"; "MIG-03" ]
    (List.map (fun (i : M.item) -> i.id) m.items);
  (match (List.nth m.items 1).kind with
  | M.Clause { source = "DeliveryFailed"; target = "AwaitingReturn"; guard = Some _; sets = [ a ] }
    ->
      Alcotest.(check string) "set field" "return_reason" a.field
  | M.Clause _ | M.Global_set _ | M.Drop _ | M.Config_change _ ->
      Alcotest.fail "MIG-02 is not the guarded clause");
  let m =
    migration
      (header
     ^ {|[A-1] drop field legacy_note, old_score.
[A-2] set risk = host ensures risk >= 0 and risk <= 100, note = "x".
[A-3] Open where (m[1]) -> Closed.
|}
      )
  in
  (match List.map (fun (i : M.item) -> i.kind) m.items with
  | [ M.Drop [ "legacy_note"; "old_score" ]; M.Global_set [ host; plain ]; M.Clause _ ] -> (
      (match host.value with
      | M.Host _ -> ()
      | M.Value _ -> Alcotest.fail "host ensures read as a value");
      match plain.value with M.Value _ -> () | M.Host _ -> Alcotest.fail "a value read as host")
  | _ -> Alcotest.fail "drop, global set and clause");
  (* An error is located *)
  (match Ears.Parse.migration_of_string (header ^ "[M-1] Open -> .\n") with
  | Error e -> Alcotest.(check int) "line" 2 e.line
  | Ok _ -> Alcotest.fail "a clause without a target parsed");
  (* The migration keywords stay names in specs *)
  match
    Ears.Parse.spec_of_string
      {|domain D {
  entity D { from: Int, field: Int, host: Bool }
  states { A }
  initial A
  events { }
  commands { }
}
|}
  with
  | Ok _ -> ()
  | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:"spec" e)

let test_resolve_split () =
  let plan, findings = resolve split_items in
  expect_kinds "the split" [] findings;
  Alcotest.(check (list string))
    "clauses, by old state"
    [
      "MIG-=PendingLabel";
      "MIG-=LabelCreated";
      "MIG-=InTransit";
      "MIG-=Delivered";
      "MIG-01";
      "MIG-02";
      "MIG-=Returned";
    ]
    (List.map (fun (c : P.clause) -> c.id) plan.clauses);
  let clause id = List.find (fun (c : P.clause) -> c.id = id) plan.clauses in
  let source id field = List.assoc field (clause id).fields in
  let computed = function P.Computed e -> Ears.Ast.string_of_expr e | _ -> "not computed" in
  Alcotest.(check string)
    "a clause's set" {|"max-attempts"|}
    (computed (source "MIG-02" "return_reason"));
  Alcotest.(check string) "the global set" {|""|} (computed (source "MIG-01" "return_reason"));
  Alcotest.(check string)
    "on an implicit clause" {|""|}
    (computed (source "MIG-=Returned" "return_reason"));
  Alcotest.(check bool) "carried" true (source "MIG-01" "delivery_attempts" = P.Carried);
  Alcotest.(check bool) "implicit" true (clause "MIG-=Returned").implicit

let test_missing_field () =
  let plan, findings = resolve "[MIG-01] DeliveryFailed -> AwaitingRedelivery.\n" in
  expect_kinds "naive" [ "migration-missing-field" ] findings;
  let f = List.hd findings in
  Alcotest.(check bool) "names the field" true (contains "return_reason" f.message);
  Alcotest.(check (list string))
    "every clause lacks it"
    (List.map (fun (c : P.clause) -> c.id) plan.clauses)
    f.rule_ids;
  (* Set and Map fields start empty *)
  let with_tags =
    spec_file (fixture "shipment.orthos") |> fun s ->
    { s with fields = s.fields @ [ ("tags", Ears.Ast.TSet TString) ] }
  in
  let _, findings = resolve ~new_spec:with_tags split_items in
  expect_kinds "a new Set" [] findings

let test_undropped_field () =
  let without_tracking =
    let s = v2 () in
    { s with fields = List.filter (fun (f, _) -> f <> "tracking_number") s.fields }
  in
  let _, findings = resolve ~new_spec:without_tracking split_items in
  expect_kinds "removed" [ "migration-undropped-field" ] findings;
  let _, findings =
    resolve ~new_spec:without_tracking (split_items ^ "[MIG-04] drop field tracking_number.\n")
  in
  expect_kinds "dropped" [] findings;
  (* A field the new spec types differently is dropped and set *)
  let retyped =
    let s = v2 () in
    {
      s with
      fields =
        List.map (fun (f, t) -> if f = "carrier" then (f, Ears.Ast.TInt) else (f, t)) s.fields;
    }
  in
  let _, findings = resolve ~new_spec:retyped split_items in
  expect_kinds "retyped" [ "migration-undropped-field"; "migration-missing-field" ] findings;
  let _, findings =
    resolve ~new_spec:retyped
      (split_items ^ "[MIG-04] drop field carrier.\n[MIG-05] set carrier = 0.\n")
  in
  expect_kinds "retyped, dropped and set" [] findings

let test_static_errors () =
  let errors what items expected =
    let _, findings = resolve (split_items ^ items) in
    expect_kinds what expected findings
  in
  errors "unknown old state" "[MIG-04] Lost -> Returned.\n" [ "unknown-name" ];
  errors "unknown new state" "[MIG-04] DeliveryFailed -> DeliveryFailed.\n" [ "unknown-name" ];
  errors "unknown field set" "[MIG-04] set reason = \"\".\n" [ "unknown-name" ];
  errors "unknown field dropped" "[MIG-04] drop field nothing.\n" [ "unknown-name" ];
  errors "the new value's type" "[MIG-04] set return_reason = 1.\n"
    [ "type-mismatch"; "invalid-update" ];
  errors "a guard over a new field" "[MIG-04] InTransit where return_reason == \"\" -> InTransit.\n"
    [ "unknown-name" ];
  errors "a guard that is no condition" "[MIG-04] InTransit where delivery_attempts -> InTransit.\n"
    [ "type-mismatch" ];
  errors "the status" "[MIG-04] InTransit -> InTransit and set status = Delivered.\n"
    [ "invalid-update" ];
  errors "set twice in a clause"
    "[MIG-04] InTransit -> InTransit and set return_reason = \"a\", return_reason = \"b\".\n"
    [ "invalid-update" ];
  errors "a duplicate ID" "[MIG-01] drop field carrier.\n"
    [ "duplicate-rule-id"; "migration-missing-field" ];
  (* host ensures: the field's name is the new value *)
  let _, findings =
    resolve
      (split_items
     ^ "[MIG-04] InTransit -> InTransit and set return_reason = host ensures return_reason != \"\" \
        and delivery_attempts >= 0.\n")
  in
  expect_kinds "host ensures" [] findings;
  let _, findings =
    resolve
      (split_items
     ^ "[MIG-04] InTransit -> InTransit and set return_reason = host ensures return_reason.\n")
  in
  expect_kinds "a host predicate that is no condition" [ "type-mismatch" ] findings

let test_resurrects_terminal () =
  let _, findings =
    resolve (split_items ^ "[MIG-04] Returned -> AwaitingReturn and set return_reason = \"back\".\n")
  in
  expect_kinds "Returned reopened" [ "migration-resurrects-terminal" ] findings;
  Alcotest.(check (list string)) "the clause" [ "MIG-04" ] (List.hd findings).rule_ids;
  (* An implicit identity resurrects too when the state stops being terminal *)
  let open_returned =
    let s = v2 () in
    {
      s with
      terminal =
        Option.map (fun t -> { t with Ears.Ast.terminal_states = [ "Delivered" ] }) s.terminal;
    }
  in
  let _, findings = resolve ~new_spec:open_returned split_items in
  expect_kinds "implicit" [ "migration-resurrects-terminal" ] findings;
  Alcotest.(check (list string))
    "the implicit clause" [ "MIG-=Returned" ] (List.hd findings).rule_ids

let test_versions () =
  let same = { (v2 ()) with version = 1 } in
  let _, findings = resolve ~new_spec:same split_items in
  expect_kinds "not newer" [ "migration-version-mismatch" ] findings;
  let other = { (v2 ()) with domain = "Parcel" } in
  let _, findings = resolve ~new_spec:other split_items in
  expect_kinds "another domain" [ "migration-version-mismatch" ] findings

let () =
  Alcotest.run "migrate_resolve"
    [
      ("parse", [ Alcotest.test_case "migration files" `Quick test_parse ]);
      ( "resolve",
        [
          Alcotest.test_case "the split" `Quick test_resolve_split;
          Alcotest.test_case "missing field" `Quick test_missing_field;
          Alcotest.test_case "undropped field" `Quick test_undropped_field;
          Alcotest.test_case "static errors" `Quick test_static_errors;
          Alcotest.test_case "resurrected terminal" `Quick test_resurrects_terminal;
          Alcotest.test_case "versions" `Quick test_versions;
        ] );
    ]
