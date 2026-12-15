open Finding_types

let syntax_error : explanation =
  {
    name = "syntax-error";
    meaning =
      "The spec does not parse; the message names the line and the token the grammar did not \
       expect.";
    fix =
      "Correct the construct at that line against the language reference. Every rule is [ID] \
       When/While/Every ... shall ... ending in a period; the domain block holds entity, states, \
       initial, events and commands.";
  }

let import_not_found : explanation =
  {
    name = "import-not-found";
    meaning =
      "An import names a spec file that does not exist at the path, resolved relative to the \
       importing spec.";
    fix =
      "Fix the path in the import declaration, or create the imported spec. Imports need a \
       spec_path, not inline source.";
  }

let invalid_ir : explanation =
  {
    name = "invalid-ir";
    meaning =
      "gen could not compile the model into a core: the target cannot express a construct, or the \
       --migration chain does not lead from one version to the next.";
    fix = "Follow the message: give the migrations in order, or report the unsupported construct.";
  }

let unknown_name : explanation =
  {
    name = "unknown-name";
    meaning =
      "A rule, predicate or declaration uses a field, param, state, event, command, enum, constant \
       or qualified name that is not declared, or a name it may not read: a constant's value reads \
       only earlier constants, a configuration value's `where` only constants and configuration \
       values, and a predicate of a definitions file only its params, the file's constants and the \
       predicates defined before it.";
    fix =
      "Declare the name in the domain block (or the imported definitions file), or fix the typo. \
       An event param must be listed in the event's declaration to be used in its rules.";
  }

let unknown_type : explanation =
  {
    name = "unknown-type";
    meaning =
      "A field, param or predicate uses a type that is neither built in (Int, Bool, String, Set, \
       Map) nor a declared enum.";
    fix = "Declare the enum at the start of the domain block, or use a built-in type.";
  }

let type_mismatch : explanation =
  {
    name = "type-mismatch";
    meaning =
      "An expression has a type its position does not accept, such as comparing an Int to a String \
       or an enum to an Int.";
    fix =
      "Change the expression to the expected type. Enum values compare only with == and != against \
       the same enum.";
  }

let signature_mismatch : explanation =
  {
    name = "signature-mismatch";
    meaning =
      "An event, command or predicate is used with the wrong number or types of arguments compared \
       to its declaration.";
    fix =
      "Make the use match the declaration, or change the declaration if the signature is really \
       what changed.";
  }

let invalid_update : explanation =
  {
    name = "invalid-update";
    meaning =
      "An update targets something that cannot be updated that way: an unknown field, a \
       wrong-typed value, or a field of another kind.";
    fix = "Update only declared entity fields with a value of the field's type; use put for Maps.";
  }

let duplicate_declaration : explanation =
  {
    name = "duplicate-declaration";
    meaning =
      "Two declarations (fields, states, events, commands, enums, predicates, constants, \
       configuration values or params) share a name.";
    fix = "Rename one of them, or delete the accidental duplicate.";
  }

let duplicate_rule_id : explanation =
  {
    name = "duplicate-rule-id";
    meaning =
      "Two rules have the same [ID]; rule IDs must be unique because findings, traces and the \
       generated core refer to rules by ID.";
    fix = "Give the new rule a fresh ID. Never renumber existing rules to resolve it.";
  }

let missing_reason : explanation =
  {
    name = "missing-reason";
    meaning = "A reject or ignore rule has no reason string.";
    fix =
      "Add the reason a reviewer needs: shall reject with \"...\" for invalid input, shall ignore \
       because \"...\" for harmless input. The reason must state why, not restate the rule.";
  }

let invalid_initial : explanation =
  {
    name = "invalid-initial";
    meaning =
      "The initial declaration names an unknown state or its where predicate is not a Bool over \
       the entity's fields.";
    fix = "Name a declared state and write the where predicate over fields only.";
  }

let field_out_of_state : explanation =
  {
    name = "field-out-of-state";
    meaning =
      "An expression reads, or an update sets, a field that exists only in some states (it is \
       declared in their payload in the states block) where the state is not known to be one of \
       them: an Every invariant, a rule whose guard does not pin the status, or a rule that leaves \
       for a state without the field.";
    fix =
      "Scope the expression to a state that has the field: write the invariant `While in S`, or \
       add a top-level `status == S` conjunct to the rule's guard. If the field is meaningful in \
       every state, declare it in the entity block instead.";
  }

let missing_state_field : explanation =
  {
    name = "missing-state-field";
    meaning =
      "A rule enters a state without giving a value to a field of that state's payload. A payload \
       field is carried over only from a source state that declares a field of the same name and \
       type, and only when the rule's guard pins the source state.";
    fix =
      "Set the field in the rule (`and set field = ...`), or pin the guard to a source state that \
       declares the field so its value carries over.";
  }

let label_leak : explanation =
  {
    name = "label-leak";
    meaning =
      "A labelled field or event parameter (such as `@pii`) flows into an `external` command that \
       does not declare `allows <label>`.";
    fix =
      "Remove the labelled data from the external command's arguments, or declare `allows <label>` \
       on the command in the `commands` block.";
  }

let unused : explanation =
  {
    name = "unused";
    meaning =
      "A declared predicate, constant or configuration value, or a predicate param its body never \
       reads, is not used.";
    fix =
      "Delete it, or use it where the condition recurs. This is a warning and never blocks a run.";
  }

let invalid_trace : explanation =
  {
    name = "invalid-trace";
    meaning = "The trace is not ITF JSON, or its states do not carry the spec's fields.";
    fix =
      "Fix the trace producer (the shell or simulator) so each state has exactly the entity's \
       fields and the status.";
  }

let trace_unknown_state : explanation =
  {
    name = "trace-unknown-state";
    meaning = "A trace state's status is not a declared state of the spec.";
    fix =
      "Fix the shell's state mapping; if the state is genuinely new, add it to the spec first, \
       with human sign-off.";
  }

let trace_not_initial : explanation =
  {
    name = "trace-not-initial";
    meaning =
      "The first state of the trace is not a valid initial state: wrong status, initial predicate \
       not holding, or non-empty Set/Map fields.";
    fix =
      "Create entities only through the initial state the spec declares; fix the shell's \
       constructor.";
  }

let trace_invariant_violation : explanation =
  {
    name = "trace-invariant-violation";
    meaning = "A state in the trace breaks an invariant of the spec.";
    fix =
      "The shell changed state outside the generated step function, or wrote bad data. Route all \
       state changes through step. Do not weaken the invariant.";
  }

let trace_forbidden_emit : explanation =
  {
    name = "trace-forbidden-emit";
    meaning = "A step in the trace emitted a command the spec forbids in that state.";
    fix =
      "The shell executed or logged a command the core did not emit. Run only the commands step \
       returns.";
  }

let trace_illegal_transition : explanation =
  {
    name = "trace-illegal-transition";
    meaning =
      "Two consecutive trace states are not related by any rule of the spec (a state change no \
       rule explains).";
    fix =
      "Find the code that changes state without calling the generated step, and route it through \
       step. Record rejected and ignored inputs as stutters (same state, no commands).";
  }

let trace_illegal_migration : explanation =
  {
    name = "trace-illegal-migration";
    meaning =
      "A version-change step in the trace does not match the migration clause for the old state, \
       or a host-computed field violates its ensures contract.";
    fix =
      "Route persisted-state migration through the generated restore / migrateFromV<n> function, \
       and fix any host function whose output violates its ensures predicate.";
  }

let trace_int_overflow : explanation =
  {
    name = "trace-int-overflow";
    meaning = "Replay left the 63-bit range that spec Ints are replayed in.";
    fix = "Bound the field with an invariant, or fix the producer that wrote the huge value.";
  }

let trace_missing_key : explanation =
  {
    name = "trace-missing-key";
    meaning = "A guard or update reads a Map key that the trace's state does not hold.";
    fix =
      "Make the trace record every key the spec reads; for a total map every enum key must be \
       present.";
  }

let trace_contract_violation : explanation =
  {
    name = "trace-contract-violation";
    meaning =
      "A call of a pure function recorded in the trace (in a state's `calls`) breaks the \
       function's contract: its arguments violate a `requires` clause, its result violates an \
       `ensures` clause, or the trace records two results for the same arguments, which a pure \
       function cannot return. The finding names the function, the clause and the arguments.";
    fix =
      "Fix the host implementation of the function so that it meets its contract for these \
       arguments (the generated `check<Fn>Contract` runs it on samples), or fix the caller that \
       passed them. Weaken the contract only if the spec's proofs still hold without it: `orthos \
       lint` shows which rules depend on it.";
  }

let trace_missing_call : explanation =
  {
    name = "trace-missing-call";
    meaning =
      "Replaying the trace needs the result of a pure function at these arguments, and no state of \
       the trace records it in its `calls`, so the rule or invariant that makes the call could not \
       be judged.";
    fix =
      "Record every call of a pure function the core makes (the function, its arguments and its \
       result) in the `calls` of the state it was made in, for example with a wrapper around the \
       implementation the shell injects.";
  }

let trace_torn_broadcast : explanation =
  {
    name = "trace-torn-broadcast";
    meaning =
      "A step of a system trace fires a rule that steps every member of a population (`step every \
       m in P with E`), and the recorded state after it leaves a member of that population as it \
       was, where the member's spec changes it. The broadcast was not atomic: some members took \
       the event and this one did not, so the system is torn between the old and the new state.";
    fix =
      "Deliver the event to every member in one transaction with the rest of the step, as the \
       generated system `step` does. A member stored apart (another table, another service) needs \
       the update inside the same transaction, or an outbox that the step writes and a worker \
       drains until every member has it.";
  }

let locked_rule_violation : explanation =
  {
    name = "locked-rule-violation";
    meaning =
      "A rule a human locked was removed, weakened (a locked invariant or forbidden emission now \
       allows what it forbade) or changed in behaviour (a locked transition rule's guard, outcome, \
       target, updates or emitted commands). Locked rules are the human's intent; the finding \
       names the rule, what changed and a witness.";
    fix =
      "Restore the locked rule exactly as it was, and fix the finding that tempted the change some \
       other way (for example by fixing the transition rules, not the invariant). Never edit the \
       lock file or its snapshot, and never re-run `orthos lock` yourself. If the finding truly \
       cannot be fixed without changing the locked rule, stop and ask the human; only a human \
       accepts such a change, with `orthos lock --accept-changes`.";
  }

let locked_rule_strengthened : explanation =
  {
    name = "locked-rule-strengthened";
    meaning =
      "A note, not a problem: a locked safety rule now forbids more than it did when it was \
       locked. This is allowed.";
    fix =
      "Nothing is required. A human can run `orthos lock` to record the stronger rule as the new \
       baseline.";
  }

let lock_file_error : explanation =
  {
    name = "lock-file-error";
    meaning =
      "The lock file is missing, is not valid, does not apply to this spec, or was edited by hand \
       so that it contradicts itself, so no locked rule could be checked.";
    fix =
      "Do not recreate or edit the lock file. Restore it from version control, or ask the human to \
       run `orthos lock <spec> RULE-ID...`.";
  }

let generated_missing : explanation =
  {
    name = "generated-missing";
    meaning = "The generated file named by `orthos gen --check -o FILE` does not exist on disk.";
    fix = "Run `orthos gen` with the same spec, target, and flags to generate the file.";
  }

let generated_stale : explanation =
  {
    name = "generated-stale";
    meaning =
      "The generated file on disk was produced from a different spec (its `spec-sha256` header \
       does not match the current spec or its imports).";
    fix = "Re-run `orthos gen` with the same spec, target, and flags to regenerate the file.";
  }

let generated_drifted : explanation =
  {
    name = "generated-drifted";
    meaning =
      "The generated file on disk differs from freshly generated code even though its \
       `spec-sha256` header matches (or its orthos header was modified or removed): the file was \
       hand-edited.";
    fix =
      "Do not edit generated cores by hand; move custom logic into the shell or update the spec, \
       then regenerate with `orthos gen`.";
  }

let system_shape : explanation =
  {
    name = "system-shape";
    meaning =
      "A system file breaks one of the shape conditions that let one generic member stand for any \
       number of them (System files in the language reference), or uses a member feature the first \
       version does not support. The message names the condition: S1 locality (a rule or invariant \
       reads an instance other than the member, its ancestors, the singletons and the instances \
       the rule addresses), S2 ownership (a rule about one member steps a singleton or an \
       ancestor, which every other member shares), S3 conjunctive coordination (`all m in P` only \
       as a conjunct of a guard that changes state, `any` only in reject and ignore rules, no \
       nested quantifiers and none in invariants or values), S4 fixed parents (a member's parent \
       link is set when it is created and never written again), S5 scoped broadcasts (a rule \
       addressed to one instance steps only it and its own children, and the rules of one event \
       address the same instances) or S6 atomicity (a rule steps each component once). Without the \
       condition, a proof on the generic product would not hold for every number of members.";
    fix =
      "Restate the rule in the shape the message gives: read a member's context through its parent \
       link (`points[r.point]`), address the instance a rule changes by key and step only its \
       children (`step every r in remotes on at`), keep shared state out of rules about one \
       member, and set parent links only when the member is created. A property that needs \
       siblings or counts is outside the first version.";
  }

let system_invariant_violation : explanation =
  {
    name = "system-invariant-violation";
    meaning =
      "A system invariant (`Every m in P shall have ...`) fails for some member: the \
       counterexample is a path of the real system with at most one member of each population, \
       from the valid initial states through the system rules and the members' own events. The \
       rule ID is the invariant, or a population whose parent link no longer names the parent the \
       member was created on.";
    fix =
      "Follow the path: usually a broadcast misses a member (a `step every` without the right \
       event, or one the member rejects), a creation starts a member with values that disagree \
       with the shared state, or an acceptance guard (`all m in P (...)`) is missing. Fix the \
       system rule or the member's rule; never weaken the invariant to silence the finding.";
  }

let broadcast_unhandled : explanation =
  {
    name = "broadcast-unhandled";
    meaning =
      "A system rule steps every member of a population with an event (`step every m in P with \
       E`), and a member can reach a state where its spec has no rule for that event: not a \
       transition, not an ignore, not a reject. A system step is atomic, so while one member sits \
       in that state the whole step is refused, for every member and every later attempt. The \
       counterexample is a path that brings a member to the state.";
    fix =
      "Decide what the member should do with the event in that state and write it in the member \
       spec: a transition, `shall ignore` if the broadcast does not concern it (a retired member, \
       say), or `shall reject` if it should veto the step. If the state should not be reachable \
       while the broadcast can happen, follow the path to the rule that lets it.";
  }

let create_not_initial : explanation =
  {
    name = "create-not-initial";
    meaning =
      "A system rule creates a member (`create P[k] ... with ...`) in a reachable situation where \
       the values it gives, together with the defaults of the fields it leaves out, break the \
       member spec's initial state: its `initial ... where`, an invariant of the initial state, or \
       a range type. The member's `create` refuses them, so the whole system step is rejected. The \
       parent link is not set by the creation: the member's own rule sets it, in the step that \
       follows (`and step it with ...`). The path ends in such a creation.";
    fix =
      "Give the field a value the initial state allows, or move the value into the step after the \
       creation (a member rule that sets it from the event). If the member spec's initial \
       condition is too strict for how the system creates members, relax it there.";
  }
