(** SIMPLIFY-01 (§4–§7): Proved simplification of guards, rules, and states. Every safe
    simplification (§4 conjunct dropping, §5 state grouping, §6 rule merging) is certified bisimilar
    by {!Spec_equiv.check}. State merges (§7) are reported as proposals alongside distinguishing
    explanations for every non-mergeable state pair. *)

type kind = Drop_conjunct | Group_states | Merge_rules | Merge_states

type suggestion = {
  id : string;
  kind : kind;
  rule_ids : string list;
  states : string list;
  description : string;
  before_text : string;
  after_text : string;
  basis : string list;
}

type state_distinction = { state_a : string; state_b : string; reason : string }

type report = {
  domain : string;
  suggestions : suggestion list;
  state_distinctions : state_distinction list;
  applied : string list;
}

val string_of_kind : kind -> string

val analyze :
  check_equiv:(Ears.Ast.spec -> Ears.Ast.spec -> bool * string list) ->
  ?locked_rules:string list ->
  Ears.Ast.spec ->
  report
(** Analyze [spec] for §4–§7 simplification opportunities. [locked_rules] are never modified. *)

val apply_safe :
  check_equiv:(Ears.Ast.spec -> Ears.Ast.spec -> bool * string list) ->
  ?locked_rules:string list ->
  ?bump:bool ->
  source:string ->
  Ears.Ast.spec ->
  (string * suggestion list, string) result
(** Apply all proved safe simplifications (§4–§6) to [source] one at a time, re-parsing and
    re-verifying equivalence against the original spec at each step. If [bump] is true, increments
    [version N] (or adds [version 2]). *)

val to_text : report -> string
val to_json : report -> Yojson.Safe.t
