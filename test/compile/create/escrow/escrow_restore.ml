(* The generated [encode] and [restore] for examples/escrow/escrow.orthos: a
   record round-trips, and [restore] reports every error of each kind at
   once, invariants by rule ID. *)

open Escrow

let errors (record : Persisted.t) =
  match restore record with
  | Ok _ -> failwith "an invalid record was accepted"
  | Error errors -> errors

let with_state (record : Persisted.t) change =
  match record.Persisted.state with
  | Some raw -> { record with Persisted.state = Some (change raw) }
  | None -> failwith "encode wrote no state"

let check what expected actual = if expected <> actual then failwith what

let () =
  let state =
    match create ~amount:100 ~fee:5 ~kyc_verified:true ~dispute_open:false with
    | Ok state -> state
    | Error _ -> failwith "valid field values rejected"
  in
  let record = encode state in
  (match restore record with
  | Ok restored ->
      check "round trip" state restored.Restored.state;
      check "nothing migrated" [] restored.Restored.migrated
  | Error _ -> failwith "the encoded state was refused");
  check "unknown version" [ Unknown_version 99 ]
    (errors { record with Persisted.version = Some 99 });
  check "hash mismatch"
    [ Hash_mismatch { version = Spec.version; hash = "sha256:0" } ]
    (errors { record with Persisted.hash = Some "sha256:0" });
  check "another spec"
    [ Bad_field { field = "spec"; expected = "\"Escrow\"" } ]
    (errors { record with Persisted.spec = Some "Order" });
  check "no state" [ Missing_field "state" ] (errors { record with Persisted.state = None });
  check "every error at once"
    [ Unknown_state "Lost"; Missing_field "state.fee"; Missing_field "state.dispute_open" ]
    (errors
       (with_state record (fun raw ->
            { raw with Raw.status = Some "Lost"; fee = None; dispute_open = None })));
  (* Well-typed, but below the minimum amount (ESC-01) with a fee above it
     (ESC-02); and Disputed without an open dispute (ESC-04) *)
  check "invariants"
    [ Invariant "ESC-01"; Invariant "ESC-02" ]
    (errors (with_state record (fun raw -> { raw with Raw.amount = Some 50; fee = Some 60 })));
  check "a state's invariant" [ Invariant "ESC-04" ]
    (errors (with_state record (fun raw -> { raw with Raw.status = Some "Disputed" })))
