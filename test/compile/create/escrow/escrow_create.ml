(* The generated [create] for examples/escrow/escrow.orthos accepts valid
   initial field values and reports every condition invalid ones violate. *)

let () =
  (match Escrow.create ~amount:100 ~fee:0 ~kyc_verified:false ~dispute_open:false with
  | Ok state ->
      if (Escrow.status state, Escrow.amount state) <> (Escrow.Created, 100) then
        failwith "create changed the field values"
  | Error _ -> failwith "valid field values rejected");
  (* An open dispute violates the initial predicate and ESC-03, an amount
     below 100 ESC-01, and a fee above the amount ESC-02. *)
  match Escrow.create ~amount:50 ~fee:60 ~kyc_verified:false ~dispute_open:true with
  | Error violations ->
      if
        violations
        <> Escrow.
             [ Invariant "initial"; Invariant "ESC-01"; Invariant "ESC-02"; Invariant "ESC-03" ]
      then failwith "unexpected violations"
  | Ok _ -> failwith "invalid field values accepted"
