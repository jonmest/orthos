module F = Ears.Finding
module M = Ears.Migration_ast
module P = Ears.Migration_plan

let fixture = Filename.concat "migrate/shipment"

let spec_file path =
  match Ears.Parse.spec_of_file path with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:path e)

let v1 () = spec_file (fixture "versions/shipment@1.orthos")
let v2 () = spec_file (fixture "shipment.orthos")

let migration source =
  match Ears.Parse.migration_of_string source with
  | Ok m -> m
  | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:"migration" e)

let header = {|migration Shipment from "versions/shipment@1.orthos" to "shipment.orthos"
|}

let resolve ?(old_spec = v1 ()) ?(new_spec = v2 ()) items =
  P.resolve ~old_spec ~new_spec (migration (header ^ items))

let kinds findings = List.map (fun (f : F.finding) -> F.string_of_kind f.kind) findings
let show findings = String.concat "\n" (List.map F.format_finding findings)

(* The notes on events handled differently during the rollout are only
   expected where a test asks for them *)
let expect_kinds ?(event_changes = false) what expected findings =
  let findings =
    if event_changes then findings
    else List.filter (fun (f : F.finding) -> f.kind <> F.MigrationEventChanged) findings
  in
  if kinds findings <> expected then
    Alcotest.failf "%s: expected [%s], got:\n%s" what (String.concat "; " expected) (show findings)

(* The split resolves without findings *)
let split_items =
  {|[MIG-01] DeliveryFailed where delivery_attempts < 3  -> AwaitingRedelivery.
[MIG-02] DeliveryFailed where delivery_attempts == 3 -> AwaitingReturn
         and set return_reason = "max-attempts".
[MIG-03] set return_reason = "".
|}

let level_of evidence ~clause ~rule =
  match
    List.find_opt
      (fun (e : Migrate.evidence) ->
        match e.subject with
        | Preservation p -> p.clause = clause && p.rule = rule
        | Totality _ | Continuation _ -> false)
      evidence
  with
  | Some e -> Migrate.describe_level e.level
  | None -> Alcotest.failf "no evidence for %s / %s" clause rule
