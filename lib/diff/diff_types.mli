type witness = Ears.Finding.witness

type comparison =
  | Same
  | Wider of witness
  | Narrower of witness
  | Different of { admitted : witness; excluded : witness }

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
  | Type
  | Function

type delta = Added of string | Removed of string | Changed of { before : string; after : string }
type interface_change = { item : item; name : string; delta : delta }

type effect_change =
  | Event_changed of { before : string; after : string }
  | Outcome_changed of { before : Ears.Ast.outcome; after : Ears.Ast.outcome }
  | Target_changed of { before : Ears.Ast.target; after : Ears.Ast.target }
  | Update_changed of {
      field : string;
      before : Ears.Ast.expr option;
      after : Ears.Ast.expr option;
    }
  | Emits_changed of { before : Ears.Ast.command_emit list; after : Ears.Ast.command_emit list }

type matched = {
  old_rule : Ears.Ast.rule;
  new_rule : Ears.Ast.rule;
  by_signature : bool;
  guard : comparison option;
  effects : effect_change list;
}

type rule_change =
  | Rule_added of Ears.Ast.rule
  | Rule_removed of Ears.Ast.rule
  | Rule_matched of matched

val unchanged : matched -> bool

type handling = Moves_to of string | Rejected | Ignored | Unhandled

type cell_change = {
  state : string;
  event : string;
  before : handling;
  before_rule : string option;
  after : handling;
  after_rule : string option;
  witness : witness;
}

type verdict =
  | Weakened of { allowed : string option; witness : witness }
  | Strengthened of { forbidden : string option; witness : witness }
  | Restated

type safety_change = {
  id : string;
  before : Ears.Ast.rule option;
  after : Ears.Ast.rule option;
  verdict : verdict;
}

type evidence_change = {
  subject : Ears.Finding.subject;
  before : Ears.Finding.level option;
  after : Ears.Finding.level option;
}

type clause_kind = Requires | Ensures

type contract_change = {
  fn : string;
  kind : clause_kind;
  clause : Ears.Ast.expr;
  weakens : bool;
  witness : witness;
}

type reachability_change =
  | Newly_reachable of { state : string; path : Ears.Finding.counterexample }
  | Newly_unreachable of { state : string; path : Ears.Finding.counterexample }

type slot = Stored of string | Param of { event : string; param : string } | Configured of string
type range_shift = Narrowed | Widened | Moved
type range_change = { slot : slot; before : string; after : string; shift : range_shift }

type t = {
  old_spec : Ears.Ast.spec;
  new_spec : Ears.Ast.spec;
  depth : int;
  interface : interface_change list;
  initial : comparison;
  rules : rule_change list;
  cells : cell_change list;
  safety : safety_change list;
  contracts : contract_change list;
  evidence : evidence_change list;
  reachability : reachability_change list;
  ranges : range_change list;
  unmapped_states : Ears.Finding.finding list;
  lost_guarantees : Ears.Finding.finding list;
  gave_up : string list;
}
