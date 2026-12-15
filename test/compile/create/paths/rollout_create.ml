(* The generated configuration API for paths/rollout.orthos: [configure]
   checks each [where], and [create], [step] and [restore] read the
   configuration they are given; [encode] does not persist it. *)

let () =
  let open Rollout in
  (match configure ~floor_ms:(-1) ~region:"us" with
  | Error errors when errors = [ Config "floor_ms" ] -> ()
  | Ok _ | Error _ -> failwith "configure accepts a negative floor");
  let config =
    match configure ~floor_ms:100 ~region:"us" with
    | Ok config -> config
    | Error _ -> failwith "configure refuses a valid configuration"
  in
  assert (config.floor_ms = 100 && config.region = "us");
  let state =
    match create ~min_ms:0 ~owner:"" config with
    | Ok state -> state
    | Error _ -> failwith "create refuses valid field values"
  in
  (match step state (Start { min = 50 }) config with
  | Rejected { rule = "RO-04"; _ } -> ()
  | Transitioned _ | Rejected _ | Ignored _ | Unhandled _ ->
      failwith "a canary below the floor starts");
  let started =
    match step state (Start { min = 100 }) config with
    | Transitioned { rule = "RO-03"; state; commands }
      when commands = [ Notify { region = "us"; min = 100 } ] ->
        state
    | Transitioned _ | Rejected _ | Ignored _ | Unhandled _ ->
        failwith "a canary at the floor does not start with Notify"
  in
  assert (status started = Canary && owner started = "us");
  let record = encode started in
  (match restore record config with
  | Ok { Restored.state; _ } when state = started -> ()
  | Ok _ | Error _ -> failwith "restore refuses the encoded state");
  let raised =
    match configure ~floor_ms:200 ~region:"us" with
    | Ok config -> config
    | Error _ -> failwith "configure refuses a raised floor"
  in
  match restore record raised with
  | Error errors when errors = [ Invariant "RO-02" ] -> ()
  | Ok _ | Error _ -> failwith "restore accepts a canary below the deployment's floor"
