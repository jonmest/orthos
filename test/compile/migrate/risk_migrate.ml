open Risk

let check what expected actual = if expected <> actual then failwith what

let () =
  let good_host = { Migration_host.score = (fun old -> if old.V1.amount > 100 then 80 else 20) } in
  let bad_host = { Migration_host.score = (fun _ -> -5) } in
  let v1_state = { V1.status = V1.Open; amount = 50 } in
  (match migrate_from_v1 v1_state good_host with
  | Ok r ->
      check "good score" 20 (score r.Restored.state);
      check "good clauses" [ "MIG-=Open" ] r.Restored.migrated
  | Error _ -> failwith "good host failed");
  let expect_err = function Ok _ -> failwith "expected error" | Error es -> es in
  check "host contract"
    [ Host_contract { field = "score"; clause = "MIG-=Open" } ]
    (expect_err (migrate_from_v1 v1_state bad_host));
  let v1_persisted =
    {
      Persisted.spec = Some V1.Spec.name;
      version = Some V1.Spec.version;
      hash = Some V1.Spec.hash;
      state = Some (V1 { V1.Raw.status = Some "Open"; amount = Some 200 });
    }
  in
  (match restore v1_persisted good_host with
  | Ok r -> check "restore score" 80 (score r.Restored.state)
  | Error _ -> failwith "restore v1 good host failed");
  check "restore host contract"
    [ Host_contract { field = "score"; clause = "MIG-=Open" } ]
    (expect_err (restore v1_persisted bad_host))
