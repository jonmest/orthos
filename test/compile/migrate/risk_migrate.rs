#[allow(dead_code)]
#[path = "risk.rs"]
mod risk;

use risk::{migrate_from_v1, restore, v1, MigrationHost, Persisted, RawState, RestoreError};

struct GoodHost;
impl MigrationHost for GoodHost {
    fn score(&self, old: &v1::State) -> i64 {
        if old.amount > 100 { 80 } else { 20 }
    }
}

struct BadHost;
impl MigrationHost for BadHost {
    fn score(&self, _old: &v1::State) -> i64 {
        -5
    }
}

fn main() {
    let v1_state = v1::State { status: v1::Status::Open, amount: 50 };
    let ok = migrate_from_v1(&v1_state, &GoodHost).expect("good host");
    assert_eq!(ok.state.score(), 20);
    assert_eq!(ok.migrated, vec!["MIG-=Open"]);

    let bad = migrate_from_v1(&v1_state, &BadHost).expect_err("bad host");
    assert_eq!(bad, vec![RestoreError::HostContract { field: "score", clause: "MIG-=Open" }]);

    let v1_persisted = Persisted {
        spec: Some(v1::SPEC.name.to_string()),
        version: Some(v1::SPEC.version),
        hash: Some(v1::SPEC.hash.to_string()),
        state: Some(RawState::V1(v1::Raw {
            status: Some(String::from("Open")),
            amount: Some(200),
        })),
    };
    let r_ok = restore(v1_persisted.clone(), &GoodHost).expect("restore v1 good host");
    assert_eq!(r_ok.state.score(), 80);

    let r_bad = restore(v1_persisted, &BadHost).expect_err("restore v1 bad host");
    assert_eq!(r_bad, vec![RestoreError::HostContract { field: "score", clause: "MIG-=Open" }]);
}
