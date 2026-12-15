#[allow(dead_code)]
#[path = "ticket.rs"]
mod ticket;

use ticket::{migrate_from_v1, restore, v1, Persisted, RawState, RestoreError, Status, TicketPayload};

fn closed(note: &str, reason: &str) -> TicketPayload {
    TicketPayload::Closed { note: note.to_string(), reason: reason.to_string() }
}

fn main() {
    // An open ticket has no payload, before and after
    let open = v1::State { payload: v1::TicketPayload::Open, amount: 5 };
    let o = migrate_from_v1(&open).expect("open ticket");
    assert_eq!(o.state.status(), Status::Open);
    assert_eq!(o.migrated, vec!["MIG-=Open"]);

    // A closed ticket carries its note and gains a reason
    let blank = v1::State { payload: v1::TicketPayload::Closed { note: String::new() }, amount: 5 };
    let b = migrate_from_v1(&blank).expect("blank note");
    assert_eq!(b.state.payload(), &closed("", "blank"));
    assert_eq!(b.migrated, vec!["MIG-01"]);
    let legacy = v1::State { payload: v1::TicketPayload::Closed { note: "done".to_string() }, amount: 5 };
    let l = migrate_from_v1(&legacy).expect("legacy note");
    assert_eq!(l.state.payload(), &closed("done", "legacy"));

    // A persisted version 1 record: the note is read only in Closed
    let v1_record = |status: &str, note: Option<&str>| Persisted {
        spec: Some(v1::SPEC.name.to_string()),
        version: Some(v1::SPEC.version),
        hash: Some(v1::SPEC.hash.to_string()),
        state: Some(RawState::V1(v1::Raw {
            status: Some(status.to_string()),
            amount: Some(7),
            note: note.map(str::to_string),
        })),
    };
    let r = restore(v1_record("Closed", Some("x"))).expect("restore closed v1");
    assert_eq!(r.state.payload(), &closed("x", "legacy"));
    let r = restore(v1_record("Open", None)).expect("restore open v1 without note");
    assert_eq!(r.state.status(), Status::Open);
    let missing = restore(v1_record("Closed", None)).expect_err("closed v1 without its note");
    assert_eq!(missing, vec![RestoreError::MissingField { field: String::from("state.note") }]);
}
