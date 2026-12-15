// The generated `create` for examples/escrow/escrow.orthos accepts valid
// initial field values and reports every condition invalid ones violate.
#[allow(dead_code)]
#[path = "escrow.rs"]
mod escrow;

use escrow::{create, EscrowInit, RestoreError, Status};

fn main() {
    let valid = create(EscrowInit { amount: 100, fee: 0, kyc_verified: false, dispute_open: false })
        .expect("valid field values rejected");
    assert_eq!(valid.status(), Status::Created);
    assert_eq!(valid.amount(), 100);

    // An open dispute violates the initial predicate and ESC-03, an amount
    // below 100 ESC-01, and a fee above the amount ESC-02.
    let invalid = create(EscrowInit { amount: 50, fee: 60, kyc_verified: false, dispute_open: true });
    let rule = |rule| RestoreError::Invariant { rule };
    assert_eq!(invalid, Err(vec![rule("initial"), rule("ESC-01"), rule("ESC-02"), rule("ESC-03")]));
}
