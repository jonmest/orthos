open Shipment

let check what expected actual = if expected <> actual then failwith what

let () =
  (* 1. Current v2 round-trip *)
  let v2 =
    match create ~carrier:"" ~tracking_number:"" ~delivery_attempts:0 ~return_reason:"" with
    | Ok s -> s
    | Error _ -> failwith "create v2"
  in
  (match restore (encode v2) with
  | Ok r ->
      check "v2 round-trip" v2 r.Restored.state;
      check "v2 migrated empty" [] r.Restored.migrated
  | Error _ -> failwith "restore v2");

  (* 2. migrate_from_v1: MIG-01 *)
  let v1_redeliv =
    {
      V1.status = V1.DeliveryFailed;
      carrier = "DHL";
      tracking_number = "T1";
      delivery_attempts = 2;
    }
  in
  (match migrate_from_v1 v1_redeliv with
  | Ok r ->
      check "MIG-01 status" AwaitingRedelivery (status r.Restored.state);
      check "MIG-01 reason" "" (return_reason r.Restored.state);
      check "MIG-01 clauses" [ "MIG-01" ] r.Restored.migrated
  | Error _ -> failwith "MIG-01 failed");

  (* 3. migrate_from_v1: MIG-02 *)
  let v1_return =
    {
      V1.status = V1.DeliveryFailed;
      carrier = "DHL";
      tracking_number = "T2";
      delivery_attempts = 3;
    }
  in
  (match migrate_from_v1 v1_return with
  | Ok r ->
      check "MIG-02 status" AwaitingReturn (status r.Restored.state);
      check "MIG-02 reason" "max-attempts" (return_reason r.Restored.state);
      check "MIG-02 clauses" [ "MIG-02" ] r.Restored.migrated
  | Error _ -> failwith "MIG-02 failed");

  (* 4. restore from v1 persisted record *)
  let v1_persisted =
    {
      Persisted.spec = Some V1.Spec.name;
      version = Some V1.Spec.version;
      hash = Some V1.Spec.hash;
      state =
        Some
          (V1
             {
               V1.Raw.status = Some "InTransit";
               carrier = Some "UPS";
               tracking_number = Some "T3";
               delivery_attempts = Some 1;
             });
    }
  in
  (match restore v1_persisted with
  | Ok r ->
      check "v1 InTransit status" InTransit (status r.Restored.state);
      check "v1 InTransit clauses" [ "MIG-=InTransit" ] r.Restored.migrated
  | Error _ -> failwith "restore v1 failed");

  let errors r = match restore r with Ok _ -> failwith "expected error" | Error es -> es in
  (* 5. Invariant re-check failure *)
  let bad_inv =
    {
      v1_persisted with
      Persisted.state =
        Some
          (V1
             {
               V1.Raw.status = Some "InTransit";
               carrier = Some "UPS";
               tracking_number = Some "T3";
               delivery_attempts = Some 99;
             });
    }
  in
  check "invariant error" [ Invariant "SHP-01" ] (errors bad_inv);

  (* 6. Unknown version *)
  check "unknown version" [ Unknown_version 99 ]
    (errors { v1_persisted with Persisted.version = Some 99 });

  (* 7. Hash mismatch *)
  check "v1 hash mismatch"
    [ Hash_mismatch { version = 1; hash = "sha256:0" } ]
    (errors { v1_persisted with Persisted.hash = Some "sha256:0" });
  check "v2 hash mismatch"
    [ Hash_mismatch { version = Spec.version; hash = "sha256:0" } ]
    (errors { (encode v2) with Persisted.hash = Some "sha256:0" })
