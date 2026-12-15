(* The generated [create] for paths/status_invariant.orthos, whose invariants
   read the status: it is evaluated as the initial state (Draft). *)

let () =
  let open Status_invariant in
  (match create ~n:5 with
  | Ok s when status s = Draft && n s = 5 -> ()
  | Ok _ | Error _ -> failwith "valid field values rejected");
  match create ~n:(-1) with
  | Error errors when errors = [ Invariant "DR-01" ] -> ()
  | Ok _ | Error _ -> failwith "expected exactly DR-01 to be violated"
