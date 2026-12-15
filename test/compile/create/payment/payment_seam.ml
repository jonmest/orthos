(* Zero-command spec test for GEN-01, GEN-02, GEN-03, and the state-scoped
   fields of LANG-01: each state holds its own payload, and encode and
   restore read and write it per state. *)

open Payment

let check what expected actual = if expected <> actual then failwith what

let advance state event =
  match step state event with
  | Transitioned { state; _ } -> state
  | Rejected _ | Ignored _ | Unhandled _ -> failwith ("no transition on " ^ event_name event)

let () =
  let (_handlers : unit command_handlers) = () in
  let _ = run_command in
  let s = match create ~amount:5 with Ok s -> s | Error _ -> failwith "create failed" in
  check "created status" Pending (status s);
  check "created payload" Payload.Pending (payload s);
  check "created amount" 5 (amount s);
  (* Entering a state builds its payload; leaving it drops it *)
  let authorized = advance s (Authorize { code = "A1" }) in
  check "authorized" (Payload.Authorized { auth_code = "A1" }) (payload authorized);
  let captured = advance authorized (Capture { id = "C1" }) in
  check "captured carries the code"
    (Payload.Captured { auth_code = "A1"; capture_id = "C1" })
    (payload captured);
  check "void drops the code" Payload.Pending (payload (advance authorized Void));
  (* Each state's record holds its payload, and restores to the same state *)
  List.iter
    (fun state ->
      match restore (encode state) with
      | Ok r -> check "round-trip" (payload state) (payload r.Restored.state)
      | Error _ -> failwith "restore failed")
    [ s; authorized; captured ];
  (match (encode s).Persisted.state with
  | Some raw -> check "a Pending record has no auth_code" None raw.Raw.auth_code
  | None -> failwith "no state");
  (* A payload field is required only in its states *)
  let record status auth_code capture_id =
    {
      (encode captured) with
      Persisted.state = Some { Raw.status = Some status; amount = Some 5; auth_code; capture_id };
    }
  in
  check "missing capture_id" (Error [ Missing_field "state.capture_id" ])
    (Result.map (fun _ -> ()) (restore (record "Captured" (Some "A1") None)));
  (match restore (record "Pending" None None) with
  | Ok r -> check "Pending needs no payload" Pending (status r.Restored.state)
  | Error _ -> failwith "Pending restore failed");
  check "POL-03" (Error [ Invariant "POL-03" ])
    (Result.map (fun _ -> ()) (restore (record "Captured" (Some "A1") (Some ""))));
  if
    parse_event { Raw_event.tag = "Anything"; fields = [] }
    <> Error [ Event_error.Unknown_event "Anything" ]
  then failwith "expected Unknown_event"
