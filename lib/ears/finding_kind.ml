open Finding_types

let string_of_kind kind = (Finding_explain.explanation kind).name

(* Every kind, in the groups the README lists them in *)
let loading = [ SyntaxError; ImportNotFound; InvalidIr ]

let typing =
  [
    UnknownName;
    UnknownType;
    TypeMismatch;
    SignatureMismatch;
    InvalidUpdate;
    DuplicateDeclaration;
    DuplicateRuleId;
    MissingReason;
    InvalidInitial;
    FieldOutOfState;
    MissingStateField;
    LabelLeak;
    Unused;
  ]

let solver =
  [
    Contradiction;
    NoInitialState;
    DeadTransition;
    ForbiddenEmit;
    InvariantViolation;
    RedundantInvariant;
    OverlappingGuards;
    CoverageGap;
    UnreachableState;
    Deadlock;
    TerminalExit;
    SuggestedInvariant;
    UnhandledReply;
    IgnoredReply;
    MissingTimeout;
    UnsoundSetStatus;
    LeakedObligation;
    ReleaseWithoutAcquire;
    NonIdempotent;
    EffectBeforePersist;
    OrderDependent;
    TemporalViolation;
    StaleReply;
    TimerRace;
    CorrelationMismatch;
    RangeViolation;
    VacuousRule;
    CounterDecreases;
    VacuousInvariant;
    VacuousTemporal;
    RedundantRule;
    UnstatedGuaranteeLost;
    FnPrecondition;
    UnrealizableContract;
    NonInductiveInvariant;
    CriticalUnproved;
    CriticalAssumesContract;
    Unknown;
  ]

let traces =
  [
    InvalidTrace;
    TraceUnknownState;
    TraceNotInitial;
    TraceInvariantViolation;
    TraceForbiddenEmit;
    TraceIllegalTransition;
    TraceIllegalMigration;
    TraceIntOverflow;
    TraceMissingKey;
    TraceContractViolation;
    TraceMissingCall;
    TraceTornBroadcast;
  ]

let locks = [ LockedRuleViolation; LockedRuleStrengthened; LockFileError ]

let migrations =
  [
    MigrationVersionMismatch;
    MigrationMissingField;
    MigrationUndroppedField;
    MigrationResurrectsTerminal;
    MigrationUnmappedState;
    MigrationOverlap;
    MigrationDeadClause;
    MigrationInvariantViolation;
    MigrationRangeViolation;
    MigrationHostAssumption;
    MigrationReachesViolation;
    MigrationDeadlock;
    MigrationReplyMismatch;
    MigrationUnhandledReply;
    MigrationEventMismatch;
    MigrationEventChanged;
  ]

let generated = [ GeneratedMissing; GeneratedStale; GeneratedDrifted ]
let systems = [ SystemShape; SystemInvariantViolation; BroadcastUnhandled; CreateNotInitial ]

let equivalence =
  [
    EquivMapInvalid;
    EquivDeclarationMismatch;
    EquivInitialMismatch;
    EquivRestoreMismatch;
    EquivStepMismatch;
    EquivUnsafeLookup;
    EquivUnsafeCall;
    EquivNewArithmetic;
  ]

let all_kinds =
  List.concat
    [ loading; typing; solver; traces; locks; migrations; generated; systems; equivalence ]

let kind_of_string name = List.find_opt (fun kind -> string_of_kind kind = name) all_kinds
