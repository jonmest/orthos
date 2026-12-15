// Zero-command spec test for GEN-01, GEN-02, GEN-03, and the state-scoped
// fields of LANG-01: each state holds its own payload, and encode and
// restore read and write it per state.
#[allow(dead_code)]
#[path = "payment.rs"]
mod payment;

use payment::{
    create, encode, parse_event, restore, run_command, step, EventError, PaymentCommand,
    PaymentCommandHandlers, PaymentEvent, PaymentInit, PaymentOutcome, PaymentPayload, PaymentState,
    RawEvent, RestoreError, Status,
};
use std::collections::BTreeMap;

struct EmptyHandlers;
impl PaymentCommandHandlers<()> for EmptyHandlers {}

fn _check_dispatch(h: &mut EmptyHandlers, cmd: PaymentCommand) {
    run_command(h, cmd);
}

fn advance(state: &PaymentState, event: PaymentEvent) -> PaymentState {
    match step(state, event) {
        PaymentOutcome::Transitioned { state, .. } => state,
        other => panic!("expected a transition, got {:?}", other),
    }
}

fn main() {
    let s = create(PaymentInit { amount: 5 }).expect("create failed");
    assert_eq!(s.status(), Status::Pending);
    assert_eq!(s.payload(), &PaymentPayload::Pending);
    assert_eq!(s.amount(), 5);

    // Entering a state builds its payload; leaving it drops it
    let authorized = advance(&s, PaymentEvent::Authorize { code: String::from("A1") });
    assert_eq!(authorized.payload(), &PaymentPayload::Authorized { auth_code: String::from("A1") });
    let captured = advance(&authorized, PaymentEvent::Capture { id: String::from("C1") });
    assert_eq!(
        captured.payload(),
        &PaymentPayload::Captured { auth_code: String::from("A1"), capture_id: String::from("C1") }
    );
    assert_eq!(advance(&authorized, PaymentEvent::Void).payload(), &PaymentPayload::Pending);

    // Each state's record holds its payload, and restores to the same state
    for state in [&s, &authorized, &captured] {
        let r = restore(encode(state)).expect("restore failed");
        assert_eq!(&r.state, state);
    }
    assert_eq!(encode(&s).state.expect("a state").auth_code, None);

    // A payload field is required only in its states
    let record = |status: &str, auth_code: Option<&str>, capture_id: Option<&str>| {
        let mut r = encode(&captured);
        let raw = r.state.as_mut().expect("a state");
        raw.status = Some(status.to_string());
        raw.auth_code = auth_code.map(str::to_string);
        raw.capture_id = capture_id.map(str::to_string);
        r
    };
    assert_eq!(
        restore(record("Captured", Some("A1"), None)),
        Err(vec![RestoreError::MissingField { field: String::from("state.capture_id") }])
    );
    assert_eq!(restore(record("Pending", None, None)).expect("Pending").state.status(), Status::Pending);
    assert_eq!(
        restore(record("Captured", Some("A1"), Some(""))),
        Err(vec![RestoreError::Invariant { rule: "POL-03" }])
    );

    let err = parse_event(&RawEvent { tag: String::from("Anything"), fields: BTreeMap::new() });
    assert_eq!(err, Err(vec![EventError::UnknownEvent { tag: String::from("Anything") }]));
}
