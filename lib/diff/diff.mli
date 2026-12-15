(** The semantic diff of two versions of a spec ([orthos diff]): what behaviour changed, not which
    text did. Both specs are encoded in one Z3 context over a shared vocabulary
    ({!Symbolic.create_pair}): a field or event param that both declare with the same type is one
    constant, and anything else is each spec's own, so a renamed field is reported as removed and
    added, never guessed.

    Unless said otherwise, a comparison is over the states both specs consider valid: the status is
    a state of both, and every invariant of both holds. A witness is a model minimised towards small
    values: the fields the compared conditions read, then the event's params. *)

type witness = Ears.Finding.witness

(** How the set of inputs one condition admits compares with another's. *)
type comparison =
  | Same
  | Wider of witness  (** the new one admits more: an input it newly admits *)
  | Narrower of witness  (** the new one admits less: an input it newly excludes *)
  | Different of { admitted : witness; excluded : witness }
      (** neither contains the other: one input each way *)

(** {1 Interface} *)

type item =
  | Domain
  | Entity
  | State
  | Event
  | Command
  | Field
  | Enum
  | Terminal
  | Import
  | Const
  | Config
  | Definition
  | Type  (** a named type ([type Percent = Int in 0..100]) *)
  | Function  (** a pure function's signature; its contract is compared clause by clause *)

(** Declarations as spec text, such as ["Fund(amount: Int)"]; a command with the events that reply
    to it, ["Charge(amount: Int) replies Paid | Declined"]. *)
type delta = Added of string | Removed of string | Changed of { before : string; after : string }

type interface_change = { item : item; name : string; delta : delta }

val command_text : Ears.Ast.spec -> Ears.Ast.signature -> string
(** A command as declared, as spec text: its payload, its role, the events that reply to it, its
    correlation and its resource effects, such as
    ["Charge(amount: Int) irreversible replies Paid | Declined"]. *)

val event_text : Ears.Ast.spec -> Ears.Ast.signature -> string
(** An event as declared, as spec text: its params, and [at-least-once]. *)

(** {1 Event rules} *)

(** How a matched rule's effect changed, as the rules are written (with named predicates). Each is
    decided with Z3 over the inputs both guards admit (over all valid inputs when no input satisfies
    both): an update written differently that always computes the same value is not a change. *)
type effect_change =
  | Event_changed of { before : string; after : string }  (** the guard is then not compared *)
  | Outcome_changed of { before : Ears.Ast.outcome; after : Ears.Ast.outcome }
      (** transition, reject or ignore became another of them *)
  | Target_changed of { before : Ears.Ast.target; after : Ears.Ast.target }
  | Update_changed of {
      field : string;
      before : Ears.Ast.expr option;
      after : Ears.Ast.expr option;
    }  (** [None]: the field is not set *)
  | Emits_changed of { before : Ears.Ast.command_emit list; after : Ears.Ast.command_emit list }
      (** other commands, another order, or arguments with other values *)

type matched = {
  old_rule : Ears.Ast.rule;
  new_rule : Ears.Ast.rule;
  by_signature : bool;  (** the IDs differ *)
  guard : comparison option;  (** [None] when the event changed *)
  effects : effect_change list;
}
(** An old rule and the new rule it became. Rules are matched by ID; the rules left are matched by
    signature, their event and the states their guard can hold in ({!Ears.Ast.guard_states}),
    preferring pairs that are equivalent, then in rule order. *)

type rule_change =
  | Rule_added of Ears.Ast.rule
  | Rule_removed of Ears.Ast.rule
  | Rule_matched of matched
      (** unchanged in behaviour when the guard is [Same] and there are no effect changes, however
          differently it is written *)

val unchanged : matched -> bool
(** The rule is unchanged in behaviour. *)

(** {1 Behaviour per (state, event) cell} *)

(** What a step does with an event in a state. *)
type handling =
  | Moves_to of string  (** a transition, to this state (the same one for a stay) *)
  | Rejected
  | Ignored
  | Unhandled  (** no rule's guard holds, or the spec does not handle the event *)

type cell_change = {
  state : string;
  event : string;
  before : handling;
  before_rule : string option;
  after : handling;
  after_rule : string option;
  witness : witness;
}
(** Inputs of an event in a state (a state of both specs) whose handling changed: one entry per pair
    of handlings, with the first rule of each spec that handles the witness ([None]: unhandled). *)

(** {1 Safety rules} *)

(** What a safety rule (an invariant or a forbidden emission) now forbids, over the conjunction of
    each spec's safety rules: an old rule is weakened when the new spec's invariants admit a state
    it forbade (or no new rule forbids an emission it did), whatever the new rule with its ID says;
    a new rule strengthens when the old invariants admitted a state it forbids (or no old rule
    forbade an emission it does). A temporal rule is compared with the rule of its ID by pattern and
    operands, each list of occurrences as a set: it is weakened when the new one is another pattern,
    is gone, or is not at least as strict in every list (fewer triggers or forbidden steps, more
    that end the scope or satisfy the precedence), and strengthened the other way round. *)
type verdict =
  | Weakened of { allowed : string option; witness : witness }
      (** [allowed] describes what is now allowed, in spec syntax when it is short; the witness is a
          state (for an emission, the state, the event and its params) the new spec allows. Empty
          for an emission no rule of the new spec makes yet, and for a temporal rule. *)
  | Strengthened of { forbidden : string option; witness : witness }
  | Restated  (** rewritten, removed or added, but forbidding what the other spec already forbade *)

type safety_change = {
  id : string;
  before : Ears.Ast.rule option;
  after : Ears.Ast.rule option;
  verdict : verdict;
}
(** [before] and [after] are the rules with the ID in each spec, if any. An ID can have both a
    [Weakened] and a [Strengthened] entry. *)

(** {1 Pure function contracts} *)

type clause_kind = Requires | Ensures

type contract_change = {
  fn : string;
  kind : clause_kind;
  clause : Ears.Ast.expr;  (** from the spec that has it *)
  weakens : bool;
  witness : witness;
}
(** A clause of the contract of a pure function both specs declare with the same signature, that the
    other spec's contract does not imply. [weakens] when callers lose a guarantee: an old [ensures]
    clause the new contract does not guarantee (for arguments both requires allow), or a new
    [requires] clause some arguments the old one allowed break. Otherwise the contract asks more of
    the implementation: a new [ensures] clause, or an old [requires] clause it no longer has. The
    witness is the arguments (and for an [ensures], a result) that tell the contracts apart. *)

(** {1 Evidence and reachability} *)

type evidence_change = {
  subject : Ears.Finding.subject;
  before : Ears.Finding.level option;
  after : Ears.Finding.level option;
}
(** A safety rule or obligation whose evidence level (from lint, on each spec) changed; [None]: no
    such rule or obligation, or lint did not run to the end. Proved inductively and proved by Spacer
    are the same level. *)

type reachability_change =
  | Newly_reachable of { state : string; path : Ears.Finding.counterexample }
      (** reached within the depth in the new spec (the path), and not in the old one, or a state
          the old spec does not have *)
  | Newly_unreachable of { state : string; path : Ears.Finding.counterexample }
      (** reached in the old spec (the path), not within the depth in the new one *)

(** {1 Ranges} *)

(** An Int slot both specs declare: a stored field, an event param or a configuration value. *)
type slot = Stored of string | Param of { event : string; param : string } | Configured of string

(** How the values a slot admits changed, its type's range (a plain Int admits every value):
    [Narrowed] admits a subset, [Widened] a superset, [Moved] neither. A narrowed input (an event
    param or a configuration value) is a strengthening of what the system accepts; a narrowed stored
    field needs a migration (its stored values may not fit: [migration-range-violation]); a stored
    field no longer as narrow weakens the proofs that assumed its bounds of every stored value. *)
type range_shift = Narrowed | Widened | Moved

type range_change = { slot : slot; before : string; after : string; shift : range_shift }
(** [before] and [after] describe the types: ["Percent (0..100)"], ["Int"]. *)

val slot_name : slot -> string
(** ["field pct"], ["event Adjust(by)"], ["config limit"] *)

(** {1 The diff} *)

type t = {
  old_spec : Ears.Ast.spec;
  new_spec : Ears.Ast.spec;
  depth : int;
  interface : interface_change list;
  initial : comparison;  (** of the valid initial states *)
  rules : rule_change list;  (** old rule order, then added rules *)
  cells : cell_change list;
  safety : safety_change list;
  contracts : contract_change list;
  evidence : evidence_change list;
  reachability : reachability_change list;
  ranges : range_change list;  (** the Int slots whose range changed *)
  unmapped_states : Ears.Finding.finding list;
      (** [migration-unmapped-state] warnings for v1 states missing from v2 that were not proved
          unreachable in v1 *)
  lost_guarantees : Ears.Finding.finding list;
      (** [unstated-guarantee-lost] warnings: facts that held in every reachable state of the old
          spec (its stated invariants, and the unstated guarantees found within a small budget,
          {!Lint.Guarantees.find}) that a path of the new spec breaks, with that path. Facts the new
          spec's invariants imply are left to lint. *)
  gave_up : string list;  (** comparisons Z3 could not decide, reported as no change *)
}

val compare :
  ?old_imports:(string * Ears.Ast.spec) list ->
  ?new_imports:(string * Ears.Ast.spec) list ->
  depth:int ->
  proof_timeout_ms:int ->
  proof_budget_ms:int ->
  Ears.Ast.spec ->
  Ears.Ast.spec ->
  t
(** Compare two type-correct specs; [depth] and the proof times are lint's and bounded model
    checking's ({!Lint.Z3_check.lint}). *)

val weakens : t -> bool
(** The change weakens safety: some safety rule is [Weakened], a contract clause [weakens], a rule
    lint had not found violated is now violated, or a stored field's range is no longer as narrow.
*)

val weakened : t -> string list
(** The IDs of the weakened safety rules, in order, without repeats (a newly violated obligation as
    ["obligation r"], a weakening contract clause as ["refund ensures `result <= paid`"], a stored
    field whose range is no longer as narrow as ["range of field pct"]). *)

val contract_clause_text : contract_change -> string
(** How {!weakened} names a contract clause. *)
