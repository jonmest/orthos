(** Locked rules ([orthos lock], [orthos lock --check]): rules a human owns, which an agent or any
    other change can neither remove, weaken nor change in behaviour without a visible human
    override.

    The lock lives in a file next to the spec, not in the spec, where the edit that silences a
    finding could delete it. It records the locked rule IDs and a snapshot of the whole spec as it
    was when they were locked. Checking diffs the snapshot against the current spec with {!Diff}, so
    a locked rule is judged by what it means, not by how it is written: rewriting an invariant into
    an equivalent one, or strengthening it, is not a violation. A copy of the whole spec rather than
    of the locked rules alone keeps every declaration they read (fields, events, states, predicates)
    exactly as locked, with no reconstruction that could drift. *)

type t

val spec : t -> string
(** The spec file name the lock applies to (without its directory). *)

val locked : t -> string list
(** The locked rule IDs, in the spec's rule order. *)

val default_path : string -> string
(** The lock file next to a spec: [escrow.orthos] gives [escrow.lock.json]. *)

val safety_ids : Ears.Ast.spec -> string list
(** Every safety rule of the spec: invariants, forbidden emissions and temporal rules. *)

val create : spec_file:string -> source:string -> Ears.Ast.spec -> string list -> (t, string) result
(** [create ~spec_file ~source spec ids] locks [ids] in [spec], whose text is [source]. Fails naming
    the IDs the spec has no rule for. *)

val to_string : t -> string
(** The lock file's content. Each locked rule appears with its text, so a reviewer of a change to
    the lock sees what is locked. *)

val of_string : string -> (t * Ears.Ast.spec, string) result
(** Read a lock file's content: the lock and the spec it snapshots. An error says what is wrong: not
    JSON, an unknown version, a locked rule the snapshot lacks, or rule texts that do not match the
    snapshot (a hand edit). *)

val snapshot : t -> string
(** The snapshot as spec text. *)

val findings :
  old_spec:Ears.Ast.spec ->
  new_spec:Ears.Ast.spec ->
  Diff.t ->
  string list ->
  Ears.Finding.finding list
(** Findings for a change: [violations_of ~old_spec ~new_spec diff locked] reports, for each locked
    rule of [old_spec] (the snapshot), a [LockedRuleViolation] error when [new_spec] removed it,
    made it another kind of rule, weakened it (a safety rule), or changed its behaviour (an event
    rule: guard, outcome, target, updates, emitted commands, or the cells it handled), each with a
    witness; and a [LockedRuleStrengthened] note when a safety rule forbids more. [diff] compares
    [old_spec] with [new_spec]. *)

val check :
  ?old_imports:(string * Ears.Ast.spec) list ->
  ?new_imports:(string * Ears.Ast.spec) list ->
  depth:int ->
  proof_timeout_ms:int ->
  proof_budget_ms:int ->
  t * Ears.Ast.spec ->
  Ears.Ast.spec ->
  Ears.Finding.finding list
(** Compare the snapshot with the current spec ({!Diff.compare}) and return {!findings} for every
    locked rule, preceded by an [Unknown] error for each comparison Z3 gave up on. *)

val cross_reference_migration :
  locked:string list ->
  migration:Migrate.result ->
  Ears.Finding.finding list ->
  Ears.Finding.finding list
(** Cross-reference lock check findings against a migration check: migration findings mentioning a
    locked rule are also reported under the lock, and [LockedRuleStrengthened] notes cross-reference
    M3 preservation evidence for that rule. *)
