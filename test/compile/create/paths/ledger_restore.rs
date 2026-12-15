// The generated `encode` and `restore` for paths/ledger.orthos: Sets, Int-
// and String-keyed Maps and a sub-machine Map round-trip, and every
// unreadable element is reported with its path.
#[allow(dead_code)]
#[path = "ledger.rs"]
mod ledger;

use ledger::{encode, restore, LedgerRaw, Persisted, RestoreError, SPEC};

fn errors(record: &Persisted, change: impl Fn(&mut LedgerRaw)) -> Vec<RestoreError> {
    let mut changed = record.clone();
    change(changed.state.as_mut().expect("encode wrote the state"));
    restore(changed).expect_err("an invalid record was accepted")
}

fn bad(field: &str, expected: &'static str) -> RestoreError {
    RestoreError::BadField { field: field.to_string(), expected }
}

fn main() {
    let initial = Persisted {
        spec: Some(SPEC.name.to_string()),
        version: Some(SPEC.version),
        hash: Some(SPEC.hash.to_string()),
        state: Some(LedgerRaw {
            status: Some("Open".to_string()),
            total: Some(12),
            note: Some("n".to_string()),
            tags: Some(vec!["a".to_string(), "x".to_string()]),
            amounts: Some(vec![(3, 7), (-1, 0)]),
            owners: Some(vec![("a".to_string(), "bob".to_string())]),
            kids: Some(vec![
                ("a".to_string(), "Active".to_string()),
                ("b".to_string(), "Idle".to_string()),
            ]),
        }),
    };
    let state = restore(initial).expect("initial restore refused").state;
    let record = encode(&state);
    assert_eq!(restore(record.clone()).expect("the encoded state was refused").state, state);

    assert_eq!(
        errors(&record, |raw| raw.tags = Some(vec!["a".to_string(), "a".to_string()])),
        vec![bad("state.tags[1]", "Set<String> without duplicates")]
    );
    assert_eq!(
        errors(&record, |raw| {
            raw.amounts = Some(vec![(3, 1), (3, 2)]);
            raw.kids = Some(vec![("a".to_string(), "Gone".to_string())]);
        }),
        vec![
            bad("state.amounts[3]", "Map<Int, Int> without duplicate keys"),
            bad("state.kids[a]", "Kid"),
        ]
    );
    assert_eq!(
        errors(&record, |raw| raw.total = Some(-1)),
        vec![RestoreError::Invariant { rule: "LG-01" }]
    );
}
