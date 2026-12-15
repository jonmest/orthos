// The generated `encode` and `restore` for examples/escrow/escrow.orthos: a
// record round-trips, and `restore` reports every error of each kind at
// once, invariants by rule ID.
#[allow(dead_code)]
#[path = "escrow.rs"]
mod escrow;

use escrow::{create, encode, restore, EscrowInit, Persisted, RestoreError, SPEC};

fn errors(record: &Persisted, change: impl Fn(&mut Persisted)) -> Vec<RestoreError> {
    let mut changed = record.clone();
    change(&mut changed);
    restore(changed).expect_err("an invalid record was accepted")
}

fn missing(field: &str) -> RestoreError {
    RestoreError::MissingField { field: field.to_string() }
}

fn main() {
    let state = create(EscrowInit { amount: 100, fee: 5, kyc_verified: true, dispute_open: false })
        .expect("valid field values rejected");
    let record = encode(&state);
    let restored = restore(record.clone()).expect("the encoded state was refused");
    assert_eq!(restored.state, state);
    assert!(restored.migrated.is_empty());

    assert_eq!(
        errors(&record, |r| r.version = Some(99)),
        vec![RestoreError::UnknownVersion { version: 99 }]
    );
    assert_eq!(
        errors(&record, |r| r.hash = Some("sha256:0".to_string())),
        vec![RestoreError::HashMismatch { version: SPEC.version, hash: "sha256:0".to_string() }]
    );
    assert_eq!(
        errors(&record, |r| r.spec = Some("Order".to_string())),
        vec![RestoreError::BadField { field: "spec".to_string(), expected: "\"Escrow\"" }]
    );
    assert_eq!(errors(&record, |r| r.state = None), vec![missing("state")]);
    assert_eq!(
        errors(&record, |r| {
            let raw = r.state.as_mut().expect("encoded");
            raw.status = Some("Lost".to_string());
            raw.fee = None;
            raw.dispute_open = None;
        }),
        vec![
            RestoreError::UnknownState { tag: "Lost".to_string() },
            missing("state.fee"),
            missing("state.dispute_open"),
        ]
    );
    // Well-typed, but below the minimum amount (ESC-01) with a fee above it
    // (ESC-02); and Disputed without an open dispute (ESC-04)
    assert_eq!(
        errors(&record, |r| {
            let raw = r.state.as_mut().expect("encoded");
            raw.amount = Some(50);
            raw.fee = Some(60);
        }),
        vec![RestoreError::Invariant { rule: "ESC-01" }, RestoreError::Invariant { rule: "ESC-02" }]
    );
    assert_eq!(
        errors(&record, |r| r.state.as_mut().expect("encoded").status = Some("Disputed".to_string())),
        vec![RestoreError::Invariant { rule: "ESC-04" }]
    );
}
