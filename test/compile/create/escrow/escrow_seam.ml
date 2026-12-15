(* Compile + runtime test of GEN-01 (parse_event), GEN-02 (opaque state),
   GEN-03 (exhaustive command handlers), and RUN-01 (to_audit_record) for Escrow. *)

open Escrow

let check what expected actual = if expected <> actual then failwith what

let () =
  (* GEN-02: opaque state getters *)
  let s0 =
    match create ~amount:250 ~fee:10 ~kyc_verified:true ~dispute_open:false with
    | Ok s -> s
    | Error _ -> failwith "create failed"
  in
  check "create status" Created (status s0);
  check "create amount" 250 (amount s0);

  (* GEN-01: parse_event *)
  let ev_fund =
    match
      parse_event { Raw_event.tag = "Fund"; fields = [ ("deposit_amount", Raw_event.Int 250) ] }
    with
    | Ok ev -> ev
    | Error _ -> failwith "valid Fund rejected"
  in
  check "parsed Fund" (Fund { deposit_amount = 250 }) ev_fund;
  let ev_cancel =
    match parse_event { Raw_event.tag = "Cancel"; fields = [] } with
    | Ok ev -> ev
    | Error _ -> failwith "valid Cancel rejected"
  in
  check "unknown event" (Error [ Event_error.Unknown_event "Nope" ])
    (parse_event { Raw_event.tag = "Nope"; fields = [] });
  check "missing field" (Error [ Event_error.Missing_field "deposit_amount" ])
    (parse_event { Raw_event.tag = "Fund"; fields = [] });
  check "bad field"
    (Error [ Event_error.Bad_field { field = "deposit_amount"; expected = "Int" } ])
    (parse_event
       { Raw_event.tag = "Fund"; fields = [ ("deposit_amount", Raw_event.String "oops") ] });

  (* GEN-03: exhaustive command handlers *)
  let handlers =
    {
      transfer_to_seller = (fun () -> "transfer");
      refund_buyer = (fun () -> "refund");
      reserve_funds = (fun () -> "reserve");
      persist_state =
        (fun st -> Printf.sprintf "persist:%s:%d" (status_name (status st)) (amount st));
      emit_audit_log = (fun () -> "audit");
      notify_dispute = (fun () -> "notify");
    }
  in
  let res_trans = step s0 ev_fund in
  let s1, dispatched =
    match res_trans with
    | Transitioned { state; commands; _ } -> (state, List.map (run_command handlers) commands)
    | Rejected _ | Ignored _ | Unhandled _ -> failwith "expected Transitioned"
  in
  check "dispatched commands" [ "persist:Funded:250"; "reserve"; "audit" ] dispatched;

  (* RUN-01: to_audit_record across all 4 outcomes *)
  let a_trans = to_audit_record "esc-1" s0 ev_fund res_trans in
  check "audit transitioned domain" "Escrow" a_trans.Audit_record.domain;
  check "audit transitioned version" Spec.version a_trans.Audit_record.version;
  check "audit transitioned outcome" "transitioned" a_trans.Audit_record.outcome;
  check "audit transitioned rule" (Some "ESC-11") a_trans.Audit_record.rule_id;
  check "audit transitioned reason" None a_trans.Audit_record.reason;
  check "audit transitioned states" ("Created", "Funded")
    (a_trans.Audit_record.from_state, a_trans.Audit_record.to_state);
  check "audit transitioned commands"
    [ "PersistState"; "ReserveFunds"; "EmitAuditLog" ]
    a_trans.Audit_record.commands;
  check "otel rule_id" (Some "ESC-11")
    (List.assoc_opt "orthos.rule_id" (audit_otel_attributes a_trans));

  (* Rejected *)
  let ev_wrong = Fund { deposit_amount = 100 } in
  let res_rej = step s0 ev_wrong in
  let a_rej = to_audit_record "esc-1" s0 ev_wrong res_rej in
  check "audit rejected outcome" "rejected" a_rej.Audit_record.outcome;
  check "audit rejected rule" (Some "ESC-17") a_rej.Audit_record.rule_id;
  check "audit rejected reason" (Some "the deposit must equal the escrow amount")
    a_rej.Audit_record.reason;

  (* Ignored *)
  let s_disp =
    match
      restore
        {
          Persisted.spec = Some Spec.name;
          version = Some Spec.version;
          hash = Some Spec.hash;
          state =
            Some
              {
                Raw.status = Some "Funded";
                amount = Some 250;
                fee = Some 10;
                kyc_verified = Some true;
                dispute_open = Some true;
              };
        }
    with
    | Ok r -> r.Restored.state
    | Error _ -> failwith "restore Funded+dispute failed"
  in
  let res_ign = step s_disp OpenDispute in
  let a_ign = to_audit_record "esc-1" s_disp OpenDispute res_ign in
  check "audit ignored outcome" "ignored" a_ign.Audit_record.outcome;
  check "audit ignored rule" (Some "ESC-20") a_ign.Audit_record.rule_id;
  check "audit ignored reason" (Some "a dispute is already open") a_ign.Audit_record.reason;

  (* Unhandled *)
  let res_unh = step s1 ev_cancel in
  let a_unh = to_audit_record "esc-1" s1 ev_cancel res_unh in
  check "audit unhandled outcome" "unhandled" a_unh.Audit_record.outcome;
  check "audit unhandled rule" None a_unh.Audit_record.rule_id;
  check "audit unhandled reason" None a_unh.Audit_record.reason
