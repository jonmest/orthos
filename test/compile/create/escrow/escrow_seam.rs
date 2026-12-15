// Compile + runtime test of GEN-01 (parse_event), GEN-02 (opaque state),
// GEN-03 (exhaustive command handlers), and RUN-01 (to_audit_record) for Escrow.
#[allow(dead_code)]
#[path = "escrow.rs"]
mod escrow;

use escrow::{
    create, parse_event, restore, run_command, step, to_audit_record, EscrowCommandHandlers,
    EscrowEvent, EscrowInit, EscrowOutcome, EscrowRaw, EscrowState, EventError, Persisted,
    RawEvent, RawValue, Status, SPEC,
};
use std::collections::BTreeMap;

struct Recorder;

impl EscrowCommandHandlers<String> for Recorder {
    fn transfer_to_seller(&mut self) -> String {
        String::from("transfer")
    }
    fn refund_buyer(&mut self) -> String {
        String::from("refund")
    }
    fn reserve_funds(&mut self) -> String {
        String::from("reserve")
    }
    fn persist_state(&mut self, state: EscrowState) -> String {
        format!("persist:{}:{}", state.status().name(), state.amount())
    }
    fn emit_audit_log(&mut self) -> String {
        String::from("audit")
    }
    fn notify_dispute(&mut self) -> String {
        String::from("notify")
    }
}

fn main() {
    // GEN-02: opaque state getters
    let s0 = create(EscrowInit { amount: 250, fee: 10, kyc_verified: true, dispute_open: false })
        .expect("create failed");
    assert_eq!(s0.status(), Status::Created);
    assert_eq!(s0.amount(), 250);

    // GEN-01: parse_event
    let ev_fund = parse_event(&RawEvent {
        tag: String::from("Fund"),
        fields: BTreeMap::from([(String::from("deposit_amount"), RawValue::Int(250))]),
    })
    .expect("valid Fund rejected");
    assert_eq!(ev_fund, EscrowEvent::Fund { deposit_amount: 250 });

    let ev_cancel = parse_event(&RawEvent { tag: String::from("Cancel"), fields: BTreeMap::new() })
        .expect("valid Cancel rejected");

    assert_eq!(
        parse_event(&RawEvent { tag: String::from("Nope"), fields: BTreeMap::new() }),
        Err(vec![EventError::UnknownEvent { tag: String::from("Nope") }])
    );
    assert_eq!(
        parse_event(&RawEvent { tag: String::from("Fund"), fields: BTreeMap::new() }),
        Err(vec![EventError::MissingField { field: String::from("deposit_amount") }])
    );
    assert_eq!(
        parse_event(&RawEvent {
            tag: String::from("Fund"),
            fields: BTreeMap::from([(
                String::from("deposit_amount"),
                RawValue::String(String::from("oops")),
            )]),
        }),
        Err(vec![EventError::BadField {
            field: String::from("deposit_amount"),
            expected: "Int",
        }])
    );

    // GEN-03: run_command
    let res_trans = step(&s0, ev_fund.clone());
    let mut rec = Recorder;
    let mut log = Vec::new();
    let s1 = match &res_trans {
        EscrowOutcome::Transitioned { state, commands, .. } => {
            for cmd in commands.iter().cloned() {
                log.push(run_command(&mut rec, cmd));
            }
            state.clone()
        }
        other => panic!("expected Transitioned, got {:?}", other),
    };
    assert_eq!(log, vec!["persist:Funded:250", "reserve", "audit"]);

    // RUN-01: to_audit_record across all 4 outcomes
    let a_trans = to_audit_record("esc-1", &s0, &ev_fund, &res_trans);
    assert_eq!(a_trans.domain, "Escrow");
    assert_eq!(a_trans.version, SPEC.version);
    assert_eq!(a_trans.entity_id, "esc-1");
    assert_eq!(a_trans.event, "Fund");
    assert_eq!(a_trans.outcome, "transitioned");
    assert_eq!(a_trans.rule_id, Some("ESC-11"));
    assert_eq!(a_trans.reason, None);
    assert_eq!(a_trans.from_state, "Created");
    assert_eq!(a_trans.to_state, "Funded");
    assert_eq!(a_trans.commands, vec!["PersistState", "ReserveFunds", "EmitAuditLog"]);
    let attrs = a_trans.otel_attributes();
    assert!(attrs.contains(&("orthos.rule_id", String::from("ESC-11"))));

    // Rejected
    let ev_wrong = EscrowEvent::Fund { deposit_amount: 100 };
    let res_rej = step(&s0, ev_wrong.clone());
    let a_rej = to_audit_record("esc-1", &s0, &ev_wrong, &res_rej);
    assert_eq!(a_rej.outcome, "rejected");
    assert_eq!(a_rej.rule_id, Some("ESC-17"));
    assert_eq!(a_rej.reason, Some("the deposit must equal the escrow amount"));

    // Ignored (restore Funded + dispute_open = true -> ESC-20)
    let s_disp = restore(Persisted {
        spec: Some(SPEC.name.to_string()),
        version: Some(SPEC.version),
        hash: Some(SPEC.hash.to_string()),
        state: Some(EscrowRaw {
            status: Some(String::from("Funded")),
            amount: Some(250),
            fee: Some(10),
            kyc_verified: Some(true),
            dispute_open: Some(true),
        }),
    })
    .expect("restore Funded+dispute failed")
    .state;
    let res_ign = step(&s_disp, EscrowEvent::OpenDispute);
    let a_ign = to_audit_record("esc-1", &s_disp, &EscrowEvent::OpenDispute, &res_ign);
    assert_eq!(a_ign.outcome, "ignored");
    assert_eq!(a_ign.rule_id, Some("ESC-20"));
    assert_eq!(a_ign.reason, Some("a dispute is already open"));

    // Unhandled
    let res_unh = step(&s1, ev_cancel.clone());
    let a_unh = to_audit_record("esc-1", &s1, &ev_cancel, &res_unh);
    assert_eq!(a_unh.outcome, "unhandled");
    assert_eq!(a_unh.rule_id, None);
    assert_eq!(a_unh.reason, None);
}
