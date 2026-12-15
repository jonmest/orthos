open Finding_types

let migration_version_mismatch : explanation =
  {
    name = "migration-version-mismatch";
    meaning =
      "A migration file's `from` and `to` are not two versions of one spec: the frozen snapshot \
       was edited after `orthos version freeze` (its hash no longer matches), the domains differ, \
       or the target version is not newer than the source (a migration that only changes \
       configuration may name the same spec twice).";
    fix =
      "Restore the snapshot from version control, or re-freeze the old version from the commit it \
       was deployed at. Bump `version N` in the new spec when it changes; never edit a frozen \
       snapshot. To change only a configuration value, migrate from the frozen current version to \
       the spec itself with a `config c from A to B` item.";
  }

let migration_missing_field : explanation =
  {
    name = "migration-missing-field";
    meaning =
      "A field of the new spec has no value in some migrated entities: the old spec has no field \
       of that name and type, and neither the clause nor a global set gives it one. Set and Map \
       fields start empty, but every other field must be set.";
    fix =
      "Add `set field = <expression over the old fields>` to the clauses that lack it, or a global \
       `[ID] set field = ...` for all of them; use `host ensures P` when only the shell can \
       compute the value.";
  }

let migration_undropped_field : explanation =
  {
    name = "migration-undropped-field";
    meaning =
      "A field of the old spec is not in the new spec (or has another type there), so migrating \
       discards its data, and the migration does not say so.";
    fix =
      "Add `[ID] drop field name.` so the loss is explicit and visible in review, or keep the \
       field in the new spec. A rename is a drop plus a `set new_name = old_name`.";
  }

let migration_resurrects_terminal : explanation =
  {
    name = "migration-resurrects-terminal";
    meaning =
      "A clause (or an implicit identity) maps entities in a terminal state of the old spec to a \
       state that is not terminal in the new spec, so finished lifecycles would start moving \
       again.";
    fix =
      "Map the terminal state to a terminal state of the new spec, or declare the target terminal. \
       If reopening finished entities is really intended, it needs the human's agreement and a new \
       spec design, not a migration.";
  }

let migration_unmapped_state : explanation =
  {
    name = "migration-unmapped-state";
    meaning =
      "Entities in a state of the old spec, with the values the witness shows, match no clause of \
       the migration: the state is not in the new spec and has no clause, or the guards of its \
       clauses leave these values uncovered. With a counterexample, the old spec reaches such an \
       entity on that path. Without one, no path within the depth does, but nothing proves that \
       none can be there, so it stays an error: stored entities may lie beyond any depth. As a \
       note, no entity can be in the state (proved), so it needs no clause.";
    fix =
      "Add a clause for the state, or widen the guards so that together they cover every value the \
       old invariants allow (end with an unguarded clause as the fallback). For values no path \
       reaches, a stronger invariant of the old spec, or a longer --proof-timeout, can prove them \
       unreachable instead.";
  }

let migration_overlap : explanation =
  {
    name = "migration-overlap";
    meaning =
      "Two clauses of one old state both match the entity in the witness. The first one wins, so \
       the later one never applies to it; the overlap is often a mistake in a guard. With a \
       counterexample the old spec reaches such an entity; as a note, no path within the depth \
       does.";
    fix =
      "Make the guards disjoint, or order the clauses so that the more specific one comes first \
       and accept the overlap.";
  }

let migration_dead_clause : explanation =
  {
    name = "migration-dead-clause";
    meaning =
      "A clause never applies: no entity the old invariants allow (or, proved by Spacer, no entity \
       the old spec can reach) satisfies its guard, or earlier clauses of the same state already \
       match every entity it matches.";
    fix = "Remove the clause, or fix its guard or the order of the clauses.";
  }

let migration_invariant_violation : explanation =
  {
    name = "migration-invariant-violation";
    meaning =
      "Migrating the entity in the witness with this clause gives a state that breaks an invariant \
       of the new spec, so the generated `restore` would refuse it. As an error with a \
       counterexample, the old spec reaches the entity on that path (violated). As a warning, the \
       witness satisfies the old invariants but no path within the depth reaches it and no proof \
       rules it out (bounded); `--require-proof` makes that an error. When the migration changes a \
       configuration value (`config c from A to B`), the entity was reached under the old value \
       and the invariant is read under the new one (`new c` in the witness).";
    fix =
      "Split the clause with guards so that each case lands in a state whose invariants it meets, \
       or set the fields the invariant reads (a clause reads a changed configuration value's new \
       value). Do not weaken the new invariant to make the migration pass.";
  }

let migration_range_violation : explanation =
  {
    name = "migration-range-violation";
    meaning =
      "Migrating the entity in the witness with this clause gives a field of the new spec a value \
       outside the range of its type: a field whose range the new version narrows (or that becomes \
       a range type) holds a stored value outside it, or a clause sets one. The generated \
       `restore` would refuse the record. As an error with a counterexample, the old spec reaches \
       the entity on that path; as a warning, no path within the depth does and no proof rules it \
       out (an error with --require-proof).";
    fix =
      "Add a clause, guarded by the values that do not fit, that sets the field to a value in the \
       range (or moves such entities to a state where the field means something else), or keep the \
       wider range. A proof that no stored value is outside the range also settles it: a stronger \
       invariant of the old spec helps.";
  }

let migration_host_assumption : explanation =
  {
    name = "migration-host-assumption";
    meaning =
      "A note, not a problem: a migration sets a field with `host ensures P`, so the shell \
       computes the value at migration time and the checks assume only P. It is a trust point.";
    fix =
      "Nothing is required. Keep P as strong as the shell can guarantee: the checks prove nothing \
       about the value beyond it.";
  }

let migration_reaches_violation : explanation =
  {
    name = "migration-reaches-violation";
    meaning =
      "An entity migrated into the new version can go on to break one of its safety rules (an \
       invariant or a forbidden emission) or end its lifecycle holding a resource it must release. \
       Lint's proofs of the new spec start from its initial states, which migrated entities never \
       pass through, so they do not cover this. The witness is the old entity and the clause that \
       migrated it is the first rule ID. The counterexample runs through the migration: the old \
       spec's path to the old entity, a `migrate` step by the clause, then the new version's path. \
       Without a counterexample (with --require-proof), the rule is only bounded for migrated \
       entities.";
    fix =
      "Migrate such entities to a state from which the new version stays safe (split the clause \
       with a guard, or set the fields the rule reads), or fix the new spec's rule that leads \
       there. Do not weaken the broken rule.";
  }

let migration_deadlock : explanation =
  {
    name = "migration-deadlock";
    meaning =
      "An entity migrated into the new version can reach a non-terminal state where no transition \
       can fire, so it is stuck for good. The counterexample is the old spec's path to the old \
       entity (the witness), a `migrate` step by its clause, then the new version's path to the \
       stuck state.";
    fix =
      "Add a transition out of that state in the new spec, or migrate such entities to a state \
       they can leave.";
  }

let migration_reply_mismatch : explanation =
  {
    name = "migration-reply-mismatch";
    meaning =
      "Old code emitted a command and entities wait for its reply (the counterexample is the old \
       spec's path that emits it), so the reply can arrive after the migration. The new version \
       declares the reply event with other params, or not at all, so the reply the other side \
       sends under the old contract does not fit the new one.";
    fix =
      "Keep the reply event's old signature in the new spec and add a new event for the new data, \
       or drain the outstanding requests (no entity waiting in the witness states) before \
       migrating.";
  }

let migration_unhandled_reply : explanation =
  {
    name = "migration-unhandled-reply";
    meaning =
      "Old code emitted a command, and its reply was still outstanding when the clause migrated \
       the entity. In the new version, the reply is rejected, or no rule handles it, where the \
       migrated entity receives it, so the entity goes on waiting for a reply that has already \
       come. With a counterexample (the old spec's path that emits the command, a `migrate` step \
       by the clause, then the new version's path to the reply), old code reaches that; as a \
       warning, a migrated entity that satisfies the invariants receives it so, but no path within \
       the depth exists.";
    fix =
      "Handle the reply in the state the clause migrates to (a transition, `stay`, or `ignore \
       because` if dropping it is intended), or migrate waiting entities to a state that handles \
       it.";
  }

let migration_event_mismatch : explanation =
  {
    name = "migration-event-mismatch";
    meaning =
      "During a rollout, old and new code run side by side, and senders built for the old version \
       keep sending its events. The new version declares this event with other params, or not at \
       all, so an event the old version handles (the counterexample is the old spec's path that \
       accepts it) no longer fits.";
    fix =
      "Keep the old signature and add a new event for the new data, or finish moving every sender \
       to the new contract before the rollout (and remove the event in a later version).";
  }

let migration_event_changed : explanation =
  {
    name = "migration-event-changed";
    meaning =
      "A note, not a problem: an event with the same signature in both versions is handled \
       differently by an old entity and by the entity the clause migrates it to (as with `orthos \
       diff`, a transition counts as the same when the clauses would migrate its target to the new \
       target). During the rollout, the outcome depends on which version handles the event. The \
       witness is the old entity and the event's params.";
    fix =
      "Nothing is required when the change is intended. Otherwise align the new version's rule \
       with the old behaviour, or make sure that only one version handles events for an entity at \
       a time.";
  }

let equiv_map_invalid : explanation =
  {
    name = "equiv-map-invalid";
    meaning =
      "The state map of `orthos diff --require equivalent` (an equivalence map file, or the \
       identity when none is given) is not a function the checks can use: an old state has no \
       clause and no state of its name in the new spec, a new state no clause maps to, a new state \
       several old states merge into without a `reverse` clause choosing one, a field a clause \
       leaves without a value, a `host` value or a config change (an equivalence map computes \
       every value), a name that does not exist, or a state-typed field next to a renamed state.";
    fix =
      "Fix the map file: give every old state a clause (`[ID] Old -> New.`), give every merged new \
       state a reverse clause (`[ID] reverse New -> Old.`) naming the old state it stands for, and \
       set every field a clause cannot carry by name (`and set f = expr`).";
  }

let equiv_declaration_mismatch : explanation =
  {
    name = "equiv-declaration-mismatch";
    meaning =
      "The two specs differ in a part `orthos diff --require equivalent` requires to be the same: \
       the domain or entity name, a configuration value's name, type or `where` (the witness is a \
       value one allows and the other does not), an event or command and its parameters, the \
       commands' roles, replies, correlation or resource effects, `at-least-once`, the imports, \
       the terminal states (up to the map), the fields where the map does not set them, or a \
       temporal or `shall not emit` rule, which equiv does not prove and so checks as written.";
    fix =
      "Restore the declaration as it was: a refactor that equiv certifies changes rules and \
       invariants, not the interface. If the change is intended, it is not a refactor: review it \
       with `orthos diff`.";
  }

let equiv_initial_mismatch : explanation =
  {
    name = "equiv-initial-mismatch";
    meaning =
      "`create` differs: an initial state one spec accepts (the witness) maps to one the other \
       refuses, or the reverse map takes a new initial state to an old one that is not initial or \
       that maps back elsewhere.";
    fix =
      "Restore the initial declaration (`initial S where ...`) or the invariants that apply in the \
       initial state, or fix the map.";
  }

let equiv_restore_mismatch : explanation =
  {
    name = "equiv-restore-mismatch";
    meaning =
      "`restore` differs: a record one spec accepts (it satisfies the field types and every stated \
       invariant) maps to one the other refuses, so the two cores load different sets of stored \
       records. The witness is the record; the message names the invariant that tells them apart. \
       A weakened or strengthened invariant is reported here, even when no path reaches the \
       record.";
    fix =
      "Restore the invariant as it was. To change what the system may hold, make the change on \
       purpose and review it with `orthos diff`; it is not a refactor.";
  }

let equiv_step_mismatch : explanation =
  {
    name = "equiv-step-mismatch";
    meaning =
      "`step` differs: on the state and event in the witness (a state the old core can hold), the \
       two specs give different results: another outcome among transitioned, rejected, ignored and \
       unhandled, another reject or ignore reason (compared exactly), other commands or another \
       order, other command arguments, or another next state (through the map). The message shows \
       both results and the rule that fired in each.";
    fix =
      "Make the new rule do what the old one did on that input: restore the reason string, the \
       command order or the guard that let another rule fire. If the change is intended, it is not \
       a refactor: review it with `orthos diff`.";
  }

let equiv_unsafe_lookup : explanation =
  {
    name = "equiv-unsafe-lookup";
    meaning =
      "The new spec reads a Map at a key it may not hold, at a point where the old spec did not: \
       generated Rust panics and OCaml raises there, even though Z3, which treats a lookup as \
       total, sees no difference. Usually a membership test moved after the lookup it guarded \
       (`m[k] == v and k in m`): guards are evaluated left to right, `and` and `or` short-circuit, \
       and a rule's guard is evaluated only when the earlier rules of its event did not match. The \
       witness is the state and event where the key is missing.";
    fix = "Test membership before the lookup, as the old spec did: `k in m and m[k] == v`.";
  }

let equiv_unsafe_call : explanation =
  {
    name = "equiv-unsafe-call";
    meaning =
      "The new spec calls a pure function with arguments its `requires` refuses, at a point where \
       the old spec made no call that fails its contract: the generated core checks the contract \
       at every call and fails the step there, though the results are otherwise the same. Usually \
       the condition that guarded the call moved after it (`refund(x) > 0 and x > 0`): guards are \
       evaluated left to right and `and` and `or` short-circuit. The witness is the state and \
       event of the failing call. Equivalence holds for every implementation that meets the \
       contracts; both specs must declare the same functions with the same contracts.";
    fix = "Keep the condition before the call, as the old spec did: `x > 0 and refund(x) > 0`.";
  }

let equiv_new_arithmetic : explanation =
  {
    name = "equiv-new-arithmetic";
    meaning =
      "The new spec computes an Int sum or difference the old one never did. Z3 treats Ints as \
       unbounded, but generated Rust and OCaml trap on overflow, so a new term can crash the core \
       where the old one did not. When the term can overflow at its evaluation point, the witness \
       shows such values.";
    fix =
      "Write the condition without the new term (compare `a < b` instead of `b - a > 0`), or reuse \
       the arithmetic the old spec already had.";
  }
