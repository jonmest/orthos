open Ears.Ast
open Smt
module Ts = Transition_system
module F = Ears.Finding

type witness = F.witness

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
  | Outcome_changed of { before : outcome; after : outcome }
  | Target_changed of { before : target; after : target }
  | Update_changed of { field : string; before : expr option; after : expr option }
  | Emits_changed of { before : command_emit list; after : command_emit list }

type matched = {
  old_rule : rule;
  new_rule : rule;
  by_signature : bool;
  guard : comparison option;
  effects : effect_change list;
}

type rule_change = Rule_added of rule | Rule_removed of rule | Rule_matched of matched

let unchanged m = m.guard = Some Same && m.effects = []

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

type safety_change = { id : string; before : rule option; after : rule option; verdict : verdict }
type evidence_change = { subject : F.subject; before : F.level option; after : F.level option }
type clause_kind = Requires | Ensures

type contract_change = {
  fn : string;
  kind : clause_kind;
  clause : expr;
  weakens : bool;
  witness : witness;
}

type reachability_change =
  | Newly_reachable of { state : string; path : F.counterexample }
  | Newly_unreachable of { state : string; path : F.counterexample }

type slot = Stored of string | Param of { event : string; param : string } | Configured of string
type range_shift = Narrowed | Widened | Moved
type range_change = { slot : slot; before : string; after : string; shift : range_shift }

type t = {
  old_spec : spec;
  new_spec : spec;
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
