// The generated `create` for paths/status_invariant.orthos, whose invariants
// read the status: it is evaluated as the initial state (Draft).
#[allow(dead_code)]
#[path = "status_invariant.rs"]
mod status_invariant;

use status_invariant::{create, DraftableInit, RestoreError, Status};

fn main() {
    let state = create(DraftableInit { n: 5 }).expect("valid field values rejected");
    assert_eq!(state.status(), Status::Draft);
    assert_eq!(
        create(DraftableInit { n: -1 }).unwrap_err(),
        vec![RestoreError::Invariant { rule: "DR-01" }]
    );
}
