(* Findings: every problem orthos reports about a spec, a model or a trace *)

(* A [Note] is not a problem: it records something a bounded check could
   not settle, such as a coverage gap in a state that is not reached within
   the search depth. *)
type severity = Error | Warning | Note

type kind =
  (* Parsing and loading *)
  | SyntaxError
  | ImportNotFound
  | InvalidIr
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
  | UnreachableState
  | Deadlock
  | TerminalExit
  | SuggestedInvariant
  | UnhandledReply
  | IgnoredReply
  | MissingTimeout
  | UnsoundSetStatus
  | LeakedObligation
  | ReleaseWithoutAcquire
  | NonIdempotent
  | EffectBeforePersist
  | OrderDependent
  | TemporalViolation
  | StaleReply
  | TimerRace
  | CorrelationMismatch
  | RangeViolation
  | VacuousRule
  | CounterDecreases
  | VacuousInvariant
  | VacuousTemporal
  | RedundantRule
  | UnstatedGuaranteeLost
  | FnPrecondition
  | UnrealizableContract
  | NonInductiveInvariant
  | CriticalUnproved
  | CriticalAssumesContract
  | Unknown
  (* Trace replay *)
  | InvalidTrace
  | TraceUnknownState
  | TraceNotInitial
  | TraceInvariantViolation
  | TraceForbiddenEmit
  | TraceIllegalTransition
  | TraceIllegalMigration
  | TraceIntOverflow
  | TraceMissingKey
  | TraceContractViolation
  | TraceMissingCall
  | TraceTornBroadcast
  (* Locked rules *)
  | LockedRuleViolation
  | LockedRuleStrengthened
  | LockFileError
  (* Migrations *)
  | MigrationVersionMismatch
  | MigrationMissingField
  | MigrationUndroppedField
  | MigrationResurrectsTerminal
  | MigrationUnmappedState
  | MigrationOverlap
  | MigrationDeadClause
  | MigrationInvariantViolation
  | MigrationRangeViolation
  | MigrationHostAssumption
  | MigrationReachesViolation
  | MigrationDeadlock
  | MigrationReplyMismatch
  | MigrationUnhandledReply
  | MigrationEventMismatch
  | MigrationEventChanged
  (* Generated code drift *)
  | GeneratedMissing
  | GeneratedStale
  | GeneratedDrifted
  (* System files *)
  | SystemShape
  | SystemInvariantViolation
  | BroadcastUnhandled
  | CreateNotInitial
  (* Equivalence (orthos diff --require equivalent) *)
  | EquivMapInvalid
  | EquivDeclarationMismatch
  | EquivInitialMismatch
  | EquivRestoreMismatch
  | EquivStepMismatch
  | EquivUnsafeLookup
  | EquivUnsafeCall
  | EquivNewArithmetic

type value =
  | Int of int
  | Bool of bool
  | String of string
  | State of string
  | Enum of string * string
  | Set of value list
  | Map of (value * value) list
  | Opaque of string

type witness = (string * value) list

type trace_position =
  | Whole_trace
  | At_state of int
  | At_step of { from_state : int; to_state : int }

type step_outcome = Transitioned of string | Rejected of string | Ignored of string | Unhandled
type emitted = { command : string; args : witness }
type call = { fn : string; args : value list; result : value }

type step = {
  event : string;
  params : witness;
  outcome : step_outcome;
  commands : emitted list;
  calls : call list;
  state : witness;
}

type counterexample = { config : witness; initial : witness; steps : step list }
type suggestion = { invariant : string; stateable : bool }

type finding = {
  severity : severity;
  kind : kind;
  rule_ids : string list;
  message : string;
  witness : witness option;
  line : int option;
  trace : trace_position option;
  counterexample : counterexample option;
  other_order : counterexample option;
  about_state : string option;
  about_event : string option;
  suggestion : suggestion option;
}

type proof_method = Inductive | Strengthened | Spacer
type level = Proved of proof_method | Bounded of int | Violated
type subject = Rule of string | Obligation of string | Correlation of string
type evidence = { subject : subject; level : level }

let subject_name = function
  | Rule id -> id
  | Obligation r -> "obligation " ^ r
  | Correlation c -> "correlation " ^ c

let string_of_level = function
  | Proved _ -> "proved"
  | Bounded _ -> "bounded"
  | Violated -> "violated"

let string_of_proof_method = function
  | Inductive -> "inductive"
  | Strengthened -> "strengthened"
  | Spacer -> "spacer"

let make ?witness ?line ?trace ?counterexample ?other_order ?state ?event ?suggestion severity kind
    rule_ids message =
  {
    severity;
    kind;
    rule_ids;
    message;
    witness;
    line;
    trace;
    counterexample;
    other_order;
    about_state = state;
    about_event = event;
    suggestion;
  }

let string_of_severity = function Error -> "error" | Warning -> "warning" | Note -> "note"

type explanation = { name : string; meaning : string; fix : string }

let has_severity severity f = f.severity = severity
let errors findings = List.filter (has_severity Error) findings
let warnings findings = List.filter (has_severity Warning) findings
let notes findings = List.filter (has_severity Note) findings
let has_errors findings = List.exists (has_severity Error) findings
