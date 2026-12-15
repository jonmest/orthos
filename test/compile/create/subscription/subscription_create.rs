// The generated core for examples/subscription/subscription.orthos takes the
// shell's implementation of `refund` and checks its contract at every call:
// a result that breaks the ensures, or arguments that break the requires,
// make the step a typed contract violation that names the function, the
// clause and the arguments, with the state unchanged.
#[allow(dead_code)]
#[path = "subscription.rs"]
mod subscription;

use std::cell::Cell;
use subscription::{
    check_refund_contract, create, refund_samples, refund_violation, step, ContractClause,
    ContractViolation, RefundArgs, Status, SubscriptionCommand, SubscriptionEvent,
    SubscriptionFunctions, SubscriptionInit, SubscriptionOutcome, SubscriptionState,
};

struct Prorated;
impl SubscriptionFunctions for Prorated {
    fn refund(&self, paid: i64, used_days: i64, period_days: i64) -> i64 {
        paid * (period_days - used_days) / period_days
    }
}

// Refunds more than was paid: breaks `result <= paid`
struct Generous;
impl SubscriptionFunctions for Generous {
    fn refund(&self, paid: i64, _used_days: i64, _period_days: i64) -> i64 {
        paid + 1
    }
}

// Gives a different answer every time
struct Drifting(Cell<i64>);
impl SubscriptionFunctions for Drifting {
    fn refund(&self, _paid: i64, _used_days: i64, _period_days: i64) -> i64 {
        self.0.set(self.0.get() + 1);
        self.0.get()
    }
}

fn settle(state: &SubscriptionState, fns: &dyn SubscriptionFunctions) -> SubscriptionOutcome {
    let cancelled = step(state, SubscriptionEvent::Cancel, fns);
    assert!(matches!(cancelled, SubscriptionOutcome::Transitioned { .. }), "Cancel did not transition");
    step(cancelled.state(), SubscriptionEvent::Settle, fns)
}

fn main() {
    let init = SubscriptionInit { paid: 3000, period_days: 30, used_days: 0, refunded: 0 };
    let state = create(init, &Prorated).expect("valid field values rejected");

    let used = step(&state, SubscriptionEvent::UseDay, &Prorated);
    match settle(used.state(), &Prorated) {
        SubscriptionOutcome::Transitioned { state, commands, .. } => {
            assert_eq!(state.refunded(), 2900);
            assert!(commands.contains(&SubscriptionCommand::PayOut { amount: 2900 }));
        }
        other => panic!("prorated refund: {other:?}"),
    }

    // An implementation that breaks the ensures: the step is a typed violation
    match settle(&state, &Generous) {
        SubscriptionOutcome::ContractViolated { violation, state } => {
            assert_eq!(
                violation,
                ContractViolation::Refund {
                    clause: ContractClause::Ensures("result <= paid"),
                    args: RefundArgs { paid: 3000, used_days: 0, period_days: 30 },
                    result: Some(3001),
                }
            );
            assert_eq!(state.status(), Status::Cancelled);
        }
        other => panic!("expected a violation of `result <= paid`: {other:?}"),
    }

    // Arguments that break the requires
    let outside = refund_violation(RefundArgs { paid: 1, used_days: 5, period_days: 3 }, None);
    assert!(matches!(
        outside,
        Some(ContractViolation::Refund { clause: ContractClause::Requires("used_days <= period_days"), .. })
    ));

    // The contract checks
    assert_eq!(check_refund_contract(&Prorated, &refund_samples()), Vec::new());
    assert!(check_refund_contract(&Generous, &refund_samples())
        .iter()
        .any(|v| matches!(v, ContractViolation::Refund { clause: ContractClause::Ensures("result <= paid"), .. })));
    let drifting = Drifting(Cell::new(0));
    let samples = [RefundArgs { paid: 1000, used_days: 0, period_days: 1 }];
    assert!(check_refund_contract(&drifting, &samples)
        .iter()
        .any(|v| matches!(v, ContractViolation::Refund { clause: ContractClause::Pure, .. })));
}
