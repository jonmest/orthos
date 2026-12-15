// Drives the generated Rust system module for examples/refunds, as drive.ts
// does the TypeScript one. run_system.sh places it next to the generated code.

// The member cores export more than this driver calls.
#![allow(dead_code)]

mod payment;
mod refund;
mod refunds;

use refunds::{RefundsEvent as Event, RefundsOutcome as Outcome};

fn main() {
    let mut world = refunds::RefundsWorld { payments: Default::default(), refunds: Default::default() };
    let mut expect = |event: Event, want: &str, rule: &str| {
        let out = refunds::step(&world, event);
        let (got, got_rule) = match &out {
            Outcome::Transitioned { rule, .. } => ("transitioned", Some(*rule)),
            Outcome::Rejected { rule, .. } => ("rejected", Some(*rule)),
            Outcome::Ignored { rule, .. } => ("ignored", Some(*rule)),
            Outcome::Unhandled { .. } => ("unhandled", None),
        };
        assert_eq!((got, got_rule), (want, Some(rule)), "{:?}", out);
        world = out.world().clone();
    };
    let s = String::from;
    expect(Event::Pay { p: s("p1") }, "transitioned", "PS-10");
    expect(Event::Capture { p: s("p1"), amount: 100 }, "transitioned", "PS-11");
    expect(Event::IssueRefund { id: s("r1"), p: s("p1"), amount: 30 }, "transitioned", "PS-20");
    expect(Event::IssueRefund { id: s("r2"), p: s("p1"), amount: 80 }, "rejected", "PS-22");
    expect(Event::IssueRefund { id: s("r1"), p: s("p1"), amount: 1 }, "rejected", "PS-21");
    let payment = &world.payments["p1"];
    assert_eq!((payment.refunded(), payment.refund_count()), (30, 1));
    assert!(!world.refunds.contains_key("r2"));
    println!("refunds system (rust): ok");
}
