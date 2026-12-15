#[allow(dead_code)]
#[path = "shipment.rs"]
mod shipment;

use shipment::{
    create, encode, migrate_from_v1, restore, v1, Persisted, RawState, RestoreError, ShipmentInit,
    Status, SPEC,
};

fn main() {
    // 1. Current v2 round-trip
    let v2 = create(ShipmentInit {
        carrier: String::new(),
        tracking_number: String::new(),
        delivery_attempts: 0,
        return_reason: String::new(),
    })
    .expect("create v2");
    let v2_restored = restore(encode(&v2)).expect("restore v2");
    assert_eq!(v2_restored.state, v2);
    assert!(v2_restored.migrated.is_empty());

    // 2. migrate_from_v1: DeliveryFailed (attempts < 3) -> AwaitingRedelivery (MIG-01)
    let v1_redeliv = v1::State {
        status: v1::Status::DeliveryFailed,
        carrier: String::from("DHL"),
        tracking_number: String::from("T1"),
        delivery_attempts: 2,
    };
    let m1 = migrate_from_v1(&v1_redeliv).expect("MIG-01");
    assert_eq!(m1.state.status(), Status::AwaitingRedelivery);
    assert_eq!(m1.state.return_reason(), "");
    assert_eq!(m1.migrated, vec!["MIG-01"]);

    // 3. migrate_from_v1: DeliveryFailed (attempts == 3) -> AwaitingReturn (MIG-02)
    let v1_return = v1::State {
        status: v1::Status::DeliveryFailed,
        carrier: String::from("DHL"),
        tracking_number: String::from("T2"),
        delivery_attempts: 3,
    };
    let m2 = migrate_from_v1(&v1_return).expect("MIG-02");
    assert_eq!(m2.state.status(), Status::AwaitingReturn);
    assert_eq!(m2.state.return_reason(), "max-attempts");
    assert_eq!(m2.migrated, vec!["MIG-02"]);

    // 4. restore from v1 persisted record
    let v1_persisted = Persisted {
        spec: Some(v1::SPEC.name.to_string()),
        version: Some(v1::SPEC.version),
        hash: Some(v1::SPEC.hash.to_string()),
        state: Some(RawState::V1(v1::Raw {
            status: Some(String::from("InTransit")),
            carrier: Some(String::from("UPS")),
            tracking_number: Some(String::from("T3")),
            delivery_attempts: Some(1),
        })),
    };
    let r1 = restore(v1_persisted.clone()).expect("restore v1");
    assert_eq!(r1.state.status(), Status::InTransit);
    assert_eq!(r1.migrated, vec!["MIG-=InTransit"]);

    // 5. Invariant re-check failure
    let mut bad_inv = v1_persisted.clone();
    bad_inv.state = Some(RawState::V1(v1::Raw {
        status: Some(String::from("InTransit")),
        carrier: Some(String::from("UPS")),
        tracking_number: Some(String::from("T3")),
        delivery_attempts: Some(99),
    }));
    let inv_errs = restore(bad_inv).expect_err("expected invariant error");
    assert!(matches!(inv_errs[0], RestoreError::Invariant { .. }));

    // 6. Unknown version
    let mut bad_ver = v1_persisted.clone();
    bad_ver.version = Some(99);
    assert_eq!(
        restore(bad_ver).expect_err("unknown version"),
        vec![RestoreError::UnknownVersion { version: 99 }]
    );

    // 7. Hash mismatch
    let mut bad_hash = v1_persisted;
    bad_hash.hash = Some(String::from("sha256:0"));
    assert_eq!(
        restore(bad_hash).expect_err("v1 hash mismatch"),
        vec![RestoreError::HashMismatch { version: 1, hash: String::from("sha256:0") }]
    );
    let mut bad_hash_v2 = encode(&v2);
    bad_hash_v2.hash = Some(String::from("sha256:0"));
    assert_eq!(
        restore(bad_hash_v2).expect_err("v2 hash mismatch"),
        vec![RestoreError::HashMismatch { version: SPEC.version, hash: String::from("sha256:0") }]
    );
}
