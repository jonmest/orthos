(** Findings: every problem orthos reports about a spec or an execution trace. Rendered as text by
    {!format_finding} and as JSON by {!Report}. *)

(** [Note] is not a problem: it records what a bounded check could not settle, such as a coverage
    gap only in states that are not reached within the search depth. Only errors fail a run. *)
type severity = Error | Warning | Note

type kind =
  (* Parsing and loading *)
  | SyntaxError
  | ImportNotFound
  | InvalidIr  (** a model the code generator cannot compile, or a broken migration chain *)
  (* Type checker *)
  | UnknownName
  | UnknownType
  | TypeMismatch
  | SignatureMismatch
  | InvalidUpdate
  | DuplicateDeclaration
  | DuplicateRuleId
  | MissingReason
  | InvalidInitial
  | FieldOutOfState
  | MissingStateField
  | LabelLeak
  | Unused
  (* Z3 *)
  | Contradiction
  | NoInitialState
  | DeadTransition
  | ForbiddenEmit
  | InvariantViolation
  | RedundantInvariant
  | OverlappingGuards
  | CoverageGap
  | UnreachableState  (** a state not reached within the search depth *)
  | Deadlock  (** a reachable non-terminal state where no transition can fire *)
  | TerminalExit  (** a transition that can change the state in a declared terminal state *)
  | SuggestedInvariant
      (** a safety rule proved only with an inductive invariant the spec does not state, which the
          finding shows *)
  | UnhandledReply
      (** a reply to a command is rejected or unhandled in a state where it is still outstanding *)
  | IgnoredReply  (** a reply is only ever ignored in a state where it is outstanding *)
  | MissingTimeout
      (** a waiting state (entered by emitting a command with [replies]) has no timeout event
          handler and is not marked [waits indefinitely] *)
  | UnsoundSetStatus
      (** [set_status] forces a child into a state whose invariants constrain child data the parent
          cannot establish *)
  | LeakedObligation
      (** a terminal state reached while a resource a command acquired is still held *)
  | ReleaseWithoutAcquire  (** a command releases a unit of a resource when none is held *)
  | NonIdempotent
      (** a duplicate of an [at-least-once] event, delivered right after it was handled, changes the
          state or emits commands again *)
  | EffectBeforePersist
      (** a rule emits an [irreversible] command before the command that [persists] the state, so a
          crash between them and a redelivery repeat the effect *)
  | OrderDependent
      (** two replies to one command can arrive in either order with different outcomes, and in one
          order the second is dropped *)
  | TemporalViolation  (** a path breaks a temporal rule (an absence or a precedence) *)
  | StaleReply
      (** a reply to an earlier attempt of a correlated command, which was emitted again since, is
          applied to the later attempt *)
  | TimerRace
      (** a timer and a reply to the request it guards both arrive, and the second fires the waiting
          state's handler again (or, for a stale timer, finds no rule) *)
  | CorrelationMismatch
      (** a correlated command is emitted with a key other than the value its key field has after
          the step *)
  | RangeViolation
      (** a rule assigns a field, or passes a command, a value outside the range of its type *)
  | VacuousRule  (** a transition rule whose guard holds in no reachable state (proved) *)
  | CounterDecreases  (** a step lowers a field declared a [counter] (FIND-07) *)
  | VacuousInvariant
      (** an invariant that holds only because its antecedent never holds in a reachable state, or
          that the types alone imply *)
  | VacuousTemporal  (** a temporal rule whose trigger never occurs (proved) *)
  | RedundantRule
      (** a rule whose inputs another rule of its event also matches, with the same outcome *)
  | UnstatedGuaranteeLost
      (** a fact that held in every reachable state of the old spec, stated or not, is broken by a
          path of the new one ([orthos diff]) *)
  | FnPrecondition
      (** a rule or invariant calls a pure function with arguments its [requires] does not allow *)
  | UnrealizableContract
      (** a pure function's [ensures] admits no result for some arguments its [requires] allows: no
          implementation meets the contract, and every proof that assumes it is vacuous there *)
  | NonInductiveInvariant
      (** the stated invariants are not inductive: generated [restore] accepts a record from which
          one step breaks one *)
  | CriticalUnproved
      (** a [@critical] safety rule is not proved for every reachable state: only model-checked to a
          depth, or checked one step *)
  | CriticalAssumesContract
      (** a [@critical] safety rule is proved only assuming the contracts of pure functions the host
          implements, which lint cannot verify *)
  | Unknown
  (* Trace replay *)
  | InvalidTrace  (** the trace is not ITF JSON matching the spec's fields *)
  | TraceUnknownState
  | TraceNotInitial  (** the first state is not a valid initial state *)
  | TraceInvariantViolation
  | TraceForbiddenEmit
  | TraceIllegalTransition
  | TraceIllegalMigration
      (** a version-change step in a trace does not match the migration plan or a host [ensures]
          contract *)
  | TraceIntOverflow  (** replay left the 63-bit range that spec Ints are replayed in *)
  | TraceMissingKey  (** the spec reads a map key the trace does not hold *)
  | TraceContractViolation
      (** a call of a pure function the trace records breaks its contract: arguments its [requires]
          does not allow, a result its [ensures] does not, or two results for the same arguments *)
  | TraceMissingCall
      (** the spec calls a pure function with arguments whose result the trace does not record *)
  | TraceTornBroadcast
      (** a system trace step leaves unchanged a member that the rule's [step every] changes *)
  (* Locked rules *)
  | LockedRuleViolation  (** a locked rule was removed, weakened or changed in behaviour *)
  | LockedRuleStrengthened  (** a locked safety rule now forbids more: a note, not a violation *)
  | LockFileError  (** the lock file is missing, unreadable or inconsistent *)
  (* Migrations *)
  | MigrationVersionMismatch
      (** the specs a migration names are not two frozen versions of one spec *)
  | MigrationMissingField
      (** a new field of the target spec that a migration clause does not set *)
  | MigrationUndroppedField
      (** an old field the target spec lacks, or types differently, that the migration does not drop
      *)
  | MigrationResurrectsTerminal
      (** a migration clause moves entities from a terminal state to a non-terminal one *)
  | MigrationUnmappedState  (** entities in an old state that no migration clause covers *)
  | MigrationOverlap  (** two migration clauses for one state match the same entity *)
  | MigrationDeadClause  (** a migration clause that never applies *)
  | MigrationInvariantViolation  (** a migrated entity breaks an invariant of the target spec *)
  | MigrationRangeViolation
      (** a migrated entity holds a value outside the range of its field's type in the target spec
      *)
  | MigrationHostAssumption  (** a migrated value the shell computes and the checks only assume *)
  | MigrationReachesViolation
      (** a migrated entity can go on, in the new version, to break a safety rule or leak a resource
      *)
  | MigrationDeadlock
      (** a migrated entity can get stuck in a non-terminal state of the new version *)
  | MigrationReplyMismatch
      (** a reply can be outstanding at migration time, and the new version declares it with another
          signature or not at all *)
  | MigrationUnhandledReply
      (** a reply outstanding at migration time is rejected or unhandled by the new version where
          the migrated entity receives it *)
  | MigrationEventMismatch
      (** an event the old version handles has another signature in the new one, or is gone, so
          senders on the old contract break during the rollout *)
  | MigrationEventChanged
      (** an event is handled differently by an old entity and by the entity it migrates to *)
  (* Generated code drift (orthos gen --check) *)
  | GeneratedMissing  (** the expected generated output file does not exist on disk *)
  | GeneratedStale  (** the generated file's spec-sha256 header does not match the current spec *)
  | GeneratedDrifted
      (** the generated file's content differs from freshly generated output even though its
          spec-sha256 header matches (hand-edited) *)
  (* System files *)
  | SystemShape
      (** a system file breaks a shape condition (S1 to S6) of the proofs for any number of members,
          or uses a member feature outside v1 *)
  | SystemInvariantViolation
      (** a path with one member breaks a system invariant, or a parent link *)
  | BroadcastUnhandled
      (** a member can reach a state with no rule for an event a [step every] broadcasts *)
  | CreateNotInitial
      (** a system rule creates a member with values its spec's initial state refuses *)
  (* Equivalence of two specs (orthos diff --require equivalent) *)
  | EquivMapInvalid  (** the state map is not a function the checks can use *)
  | EquivDeclarationMismatch  (** a declaration, or a part equiv checks as written, differs *)
  | EquivInitialMismatch  (** [create] accepts other initial states *)
  | EquivRestoreMismatch  (** [restore] accepts other records *)
  | EquivStepMismatch  (** [step] gives another result on a state the old core can hold *)
  | EquivUnsafeLookup  (** the new spec reads a Map key it may not hold where the old one did not *)
  | EquivUnsafeCall
      (** the new spec calls a pure function outside its [requires] where the old one made no such
          call *)
  | EquivNewArithmetic  (** the new spec computes an Int sum or difference the old one did not *)

(** A concrete witness value, typed so that machine consumers need not parse rendered text. *)
type value =
  | Int of int
  | Bool of bool
  | String of string
  | State of string  (** a state name of the spec or of a sub-machine *)
  | Enum of string * string  (** enum name and value: [Slot::A] *)
  | Set of value list
  | Map of (value * value) list  (** key, value; a sub-machine's value is its status *)
  | Opaque of string  (** a solver value with no typed rendering, verbatim *)

type witness = (string * value) list
(** Named values, in a meaningful order (fields before event params). *)

(** Where in an execution trace a finding was observed; trace states are identified by their ITF
    index. *)
type trace_position =
  | Whole_trace
  | At_state of int
  | At_step of { from_state : int; to_state : int }

(** How a step of a counterexample was handled, with the rule's ID. *)
type step_outcome =
  | Transitioned of string
  | Rejected of string
  | Ignored of string
  | Unhandled  (** no rule matches the event: the state is unchanged *)

type emitted = { command : string; args : witness }
(** A command a step emitted, with its payload named by the command's declared fields. *)

type call = { fn : string; args : value list; result : value }
(** A call of a pure function on a path: the values the solver chose for its arguments and its
    result, within the function's contract. *)

type step = {
  event : string;
  params : witness;
  outcome : step_outcome;
  commands : emitted list;
  calls : call list;
  state : witness;
}
(** One step of a counterexample: the event and its params, how it was handled, the commands it
    emitted in order, the pure-function calls the rules of its event make, and every field after it.
    Replaying the step with an implementation that returns [calls]' results gives exactly this
    outcome. *)

type counterexample = { config : witness; initial : witness; steps : step list }
(** A path from a valid initial state, found by bounded model checking: the generated [step]
    function, run from [initial] on these events, produces exactly these outcomes, commands and
    states. [config] holds the spec's configuration values on the path (none for a spec without
    them): they never change, so the states leave them out. *)

type suggestion = { invariant : string; stateable : bool }
(** An inductive invariant a proof needed that the spec does not state: in spec syntax when
    [stateable] (it type-checks as a rule and means exactly what was proved), otherwise in the
    solver's notation. *)

type finding = {
  severity : severity;
  kind : kind;
  rule_ids : string list;
  message : string;
  witness : witness option;
  line : int option;  (** source line, when the finding has one *)
  trace : trace_position option;  (** set for trace replay findings *)
  counterexample : counterexample option;
      (** set when bounded model checking reached the finding *)
  other_order : counterexample option;
      (** for an [order-dependent] finding with a counterexample: its last two events swapped, as a
          path from the state before them *)
  about_state : string option;  (** the declared state the finding is about, when it is about one *)
  about_event : string option;
      (** the event the finding is about; with [about_state], the cell of the state x event table (a
          coverage gap) *)
  suggestion : suggestion option;
      (** set for a [SuggestedInvariant] note, and for a [NonInductiveInvariant] warning with a
          strengthening to state *)
}

(** How a safety rule was proved for every reachable state. *)
type proof_method =
  | Inductive
      (** it is in the largest set of the spec's invariants that is inductive on its own, or that
          set implies it *)
  | Strengthened
      (** it is in the largest set of the spec's invariants and inferred candidate lemmas (bounds,
          relations between fields, states not entered, temporal monitors) that is inductive
          together: plain SMT, used when Spacer cannot settle it *)
  | Spacer
      (** Z3's Spacer engine found an inductive invariant that implies it, checked independently *)

(** How strongly lint established a safety rule (an invariant, a forbidden emission or a temporal
    rule). *)
type level =
  | Proved of proof_method  (** holds in every reachable state *)
  | Bounded of int
      (** no violation on any path of up to this many steps; 0 when bounded model checking was off,
          so only the one-step check ran *)
  | Violated  (** a path from a valid initial state breaks it *)

(** What evidence is about: a safety rule (an invariant, a forbidden emission or a temporal rule) by
    its ID, the obligation to release a resource before the lifecycle ends, by the resource's name,
    or that no stale reply to a correlated command is ever applied, by the command's name. *)
type subject = Rule of string | Obligation of string | Correlation of string

type evidence = { subject : subject; level : level }

val subject_name : subject -> string
(** The rule's ID, ["obligation r"] or ["correlation C"]. *)

val string_of_level : level -> string

val string_of_proof_method : proof_method -> string
(** ["inductive"], ["strengthened"] or ["spacer"]. *)

val make :
  ?witness:witness ->
  ?line:int ->
  ?trace:trace_position ->
  ?counterexample:counterexample ->
  ?other_order:counterexample ->
  ?state:string ->
  ?event:string ->
  ?suggestion:suggestion ->
  severity ->
  kind ->
  string list ->
  string ->
  finding

val string_of_severity : severity -> string

val string_of_kind : kind -> string
(** The stable kebab-case name used in text and JSON output. *)

val all_kinds : kind list
(** Every kind, for tools that list or look kinds up by name. *)

val kind_of_string : string -> kind option
(** The kind whose {!string_of_kind} is the given name. *)

type explanation = {
  name : string;  (** the stable kebab-case name used in text and JSON output *)
  meaning : string;
  fix : string;
}
(** What a finding kind means and how it is typically fixed, written for a coding agent iterating on
    a spec. The match is exhaustive, so a new kind cannot be added without an explanation. *)

val explanation : kind -> explanation

val string_of_witness : witness -> string
(** A witness as ["name = value, ..."]. *)

val string_of_emitted : emitted -> string
(** A command with its payload values in declared order: ["Name(v1, v2)"]. *)

val string_of_call : call -> string
(** ["refund(100, 3, 30) = 90"]. *)

val string_of_value : value -> string
(** [Int], [Bool] and [State] print bare, [String] quoted, collections in braces. *)

val string_of_step_outcome : step_outcome -> string

val status_first : witness -> witness
(** The same witness with the status (if any) moved first. *)

val string_of_event : step -> string
(** A step's event with its params: ["Pay(amount = 5)"], or the bare name. *)

type field_change = { field : string; before : value option; after : value option }
(** What one step did to one field. A state-scoped field has no value outside its states:
    [before = None] when the step enters such a state, [after = None] when it leaves it. *)

val field_changes : before:witness -> after:witness -> field_change list
(** The fields whose value differs between two consecutive states, the status first, then the fields
    of [after] in their order, then the fields [after] no longer holds. Unchanged fields are left
    out. *)

val string_of_field_change : field_change -> string
(** ["attempts: 0 -> 1"]; a missing side reads ["(absent)"]. *)

val errors : finding list -> finding list
val warnings : finding list -> finding list
val notes : finding list -> finding list
val has_errors : finding list -> bool

val format_finding : ?file:string -> finding -> string
(** ["file:line: error[kind] ids: message"], followed by the witness on its own line, then the
    counterexample and the other order (if any) one step per line; the location prefix is omitted
    when the finding has no line. *)

val format_counterexample : counterexample -> string
(** A path as {!format_finding} shows it, indented by two spaces, as a delta trace: a header line,
    the configuration, the initial state in full (step 0, the status first), then per step a line
    with the event and the rule that handled it, followed by the pure-function calls, the fields it
    changed ({!string_of_field_change}, or ["(no state change)"]) and the commands it emitted. *)
