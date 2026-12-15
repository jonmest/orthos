// The generated named and range types of paths/meter.orthos: `TryFrom`
// checks the range, `parse_event` and `restore` refuse a value outside
// it, and the step builds only values in range.
#[allow(dead_code)]
#[path = "meter.rs"]
mod meter;

use meter::{
    configure, create, encode, parse_event, restore, step, Count, EventError, MeterConfigValues,
    MeterEvent, MeterInit, MeterOutcome, OrderId, Percent, RawEvent, RawValue, RestoreError, UserId,
};

fn main() {
    // The checked constructor
    assert_eq!(Percent::try_from(101), Err("Percent (0..100)"));
    assert!(Percent::try_from(-1).is_err());
    assert_eq!(Percent::try_from(100).map(Percent::get), Ok(100));
    assert!(Count::try_from(-1).is_err());

    let config = configure(MeterConfigValues { cap: Percent::try_from(50).unwrap() })
        .expect("a valid cap was refused");
    let state = create(
        MeterInit {
            pct: Percent::try_from(0).unwrap(),
            hits: Count::try_from(0).unwrap(),
            order: OrderId::from("o-1"),
            owner: UserId::from("u-1"),
        },
        &config,
    )
    .expect("valid field values were refused");

    // parse_event refuses a param outside its range, with the range
    let bump = |by: i64| RawEvent {
        tag: "Bump".to_string(),
        fields: [("by".to_string(), RawValue::Int(by))].into_iter().collect(),
    };
    assert_eq!(
        parse_event(&bump(101)),
        Err(vec![EventError::BadField { field: "by".to_string(), expected: "Percent (0..100)" }])
    );
    let by30 = parse_event(&bump(30)).expect("by = 30 was refused");
    assert_eq!(by30, MeterEvent::Bump { by: Percent::try_from(30).unwrap() });

    let open = MeterEvent::Open { order: OrderId::from("o-2"), owner: UserId::from("u-2") };
    let active = step(&state, open, &config).state().clone();
    assert_eq!(active.order().as_str(), "o-2");
    let bumped = match step(&active, by30.clone(), &config) {
        MeterOutcome::Transitioned { rule: "M-02", state, .. } => state,
        other => panic!("a Bump under the cap: {:?}", other),
    };
    assert_eq!(bumped.pct().get(), 30);
    assert_eq!(bumped.hits().get(), 1);
    match step(&bumped, by30, &config) {
        MeterOutcome::Rejected { rule: "M-03", .. } => {}
        other => panic!("a Bump over the cap: {:?}", other),
    }

    // restore refuses a stored value outside its range
    let record = encode(&bumped);
    assert_eq!(restore(record.clone(), &config).expect("the encoded state was refused").state, bumped);
    let mut tampered = record;
    tampered.state.as_mut().expect("encode wrote the state").pct = Some(101);
    assert_eq!(
        restore(tampered, &config).expect_err("pct = 101 was restored"),
        vec![RestoreError::BadField { field: "state.pct".to_string(), expected: "Percent (0..100)" }]
    );
}
