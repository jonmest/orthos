// The generated configuration API for paths/rollout.orthos: `configure`
// checks each `where`, and `create`, `step` and `restore` read the
// configuration they are given; `encode` does not persist it.
#[allow(dead_code)]
#[path = "rollout.rs"]
mod rollout;

use rollout::{
    configure, create, encode, restore, step, ConfigError, RestoreError, RolloutCommand,
    RolloutConfigValues, RolloutEvent, RolloutInit, RolloutOutcome, Status,
};

fn main() {
    assert_eq!(
        configure(RolloutConfigValues { floor_ms: -1, region: "us".to_string() }),
        Err(vec![ConfigError { name: "floor_ms" }])
    );
    let config = configure(RolloutConfigValues { floor_ms: 100, region: "us".to_string() })
        .expect("a valid configuration was refused");
    assert_eq!(config.floor_ms(), 100);
    assert_eq!(config.region(), "us");

    let state = create(RolloutInit { min_ms: 0, owner: String::new() }, &config)
        .expect("valid field values were refused");

    match step(&state, RolloutEvent::Start { min: 50 }, &config) {
        RolloutOutcome::Rejected { rule: "RO-04", .. } => {}
        other => panic!("a canary below the floor: {:?}", other),
    }
    let started = match step(&state, RolloutEvent::Start { min: 100 }, &config) {
        RolloutOutcome::Transitioned { rule: "RO-03", state, commands } => {
            assert_eq!(commands, vec![RolloutCommand::Notify { region: "us".to_string(), min: 100 }]);
            state
        }
        other => panic!("a canary at the floor: {:?}", other),
    };
    assert_eq!(started.status(), Status::Canary);
    assert_eq!(started.owner(), "us");

    let record = encode(&started);
    assert_eq!(restore(record.clone(), &config).expect("the encoded state was refused").state, started);
    let raised = configure(RolloutConfigValues { floor_ms: 200, region: "us".to_string() })
        .expect("a raised floor was refused");
    assert_eq!(
        restore(record, &raised).expect_err("a canary below the floor was restored"),
        vec![RestoreError::Invariant { rule: "RO-02" }]
    );
}
