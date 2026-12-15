open Ticket

let check what expected actual = if expected <> actual then failwith what

let () =
  let expect_ok what = function Ok r -> r | Error _ -> failwith what in
  (* An open ticket has no payload, before and after *)
  let o = expect_ok "open ticket" (migrate_from_v1 { V1.payload = V1.Payload.Open; amount = 5 }) in
  check "open status" Open (status o.Restored.state);
  check "open clauses" [ "MIG-=Open" ] o.Restored.migrated;
  (* A closed ticket carries its note and gains a reason *)
  let closed note = { V1.payload = V1.Payload.Closed { note }; amount = 5 } in
  let b = expect_ok "blank note" (migrate_from_v1 (closed "")) in
  check "blank payload" (Payload.Closed { note = ""; reason = "blank" }) (payload b.Restored.state);
  check "blank clause" [ "MIG-01" ] b.Restored.migrated;
  let l = expect_ok "legacy note" (migrate_from_v1 (closed "done")) in
  check "legacy payload"
    (Payload.Closed { note = "done"; reason = "legacy" })
    (payload l.Restored.state);
  (* A persisted version 1 record: the note is read only in Closed *)
  let v1 status note =
    {
      Persisted.spec = Some V1.Spec.name;
      version = Some V1.Spec.version;
      hash = Some V1.Spec.hash;
      state = Some (V1 { V1.Raw.status = Some status; amount = Some 7; note });
    }
  in
  let r = expect_ok "restore closed v1" (restore (v1 "Closed" (Some "x"))) in
  check "restored payload"
    (Payload.Closed { note = "x"; reason = "legacy" })
    (payload r.Restored.state);
  let r = expect_ok "restore open v1" (restore (v1 "Open" None)) in
  check "restored open" Open (status r.Restored.state);
  match restore (v1 "Closed" None) with
  | Ok _ -> failwith "closed v1 without its note"
  | Error errors -> check "missing note" [ Missing_field "state.note" ] errors
