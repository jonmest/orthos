(** Questions about a spec ([orthos harden --only questions]): a finite checklist of yes/no
    questions about what the lifecycle allows, generated from the spec's structure and answered by
    Orthos's engines, so that an author (or an agent) sees what the spec permits without having
    asked for it.

    Families, in priority order:
    - after a terminal state, or a state the author marks, can each command be emitted (and, after a
      marked state, each other state be entered)?
    - can each command be emitted twice for one entity, and (when it can) again before the state
      changes?
    - can each state be entered again after it was left?
    - from each state, can each other state be reached?
    - can each Int field decrease, or increase?

    Every question but the last family is the negation of a temporal rule (an absence,
    [After P, the system shall never Q.]): bounded model checking answers "yes" with a shortest path
    that breaks it, and Spacer "no" with a proof (otherwise "no" only within the depth). That rule
    is the question's suggestion: pasting it turns "no, that is wrong" into a checked rule, which
    lint then reports violated by the same path. Monotonicity has no stateable rule (the language
    has no rule over two consecutive states); its "yes" names the rule that changes the field.

    A question the spec already answers is not asked; it is listed with what decides it: a temporal
    rule at least as strict, a forbidden emission in a terminal state, the [terminal] declaration, a
    rule written for exactly that move from a pinned state, a state no path reaches
    ([unreachable-state]), a field no rule writes, or a command that [persists] the state (emitted
    on every change by design).

    Questions are ranked so the surprising ones come first: a "yes" after a terminal or marked
    state, a duplicate of an [irreversible] command, a "yes" from a state whose name sounds final
    (cancelled, refunded, closed, ...), a field that can go down; "no" answers last. A recorded
    answer ({!ask}'s [recorded]) that still holds hides the question; one that no longer holds puts
    it first. *)

type family =
  | After_state  (** after a terminal or marked state *)
  | Emitted_twice
  | Emitted_again_in_state  (** again before the state changes *)
  | Reentered
  | Reaches
  | Decreases
  | Increases
  | Pattern of Patterns.kind  (** a recognised pattern's question (FIND-08) *)

val string_of_family : family -> string

type answer =
  | Yes of Ears.Finding.counterexample  (** a shortest path that does it *)
  | No_proved  (** no path does it (Spacer) *)
  | No_within of int  (** no path of up to this many steps does it; not proved *)

val string_of_answer : answer -> string
(** ["yes"] or ["no"]. *)

val says_yes : answer -> bool

type question = {
  key : string;  (** stable across runs, such as ["after:Refunded:emit:TransferFunds"] *)
  family : family;
  text : string;  (** the question, in words *)
  pattern : Ears.Ast.pattern option;
      (** the temporal rule that forbids what the question asks about; [None] for monotonicity *)
  answer : answer;
  last_rule : string option;  (** for a "yes": the rule that fired in the path's last step *)
  score : int;  (** rank: higher first *)
  why : string list;  (** what makes it rank high, in words *)
  recorded : bool option;  (** the answer recorded for it ([true]: "yes"), if any *)
}

val settled : question -> bool
(** The question was answered as recorded: it is hidden unless all are shown. *)

type decided = { d_key : string; d_text : string; by : string list; how : string }
(** A question not asked, because the spec answers it. *)

type result = {
  questions : question list;  (** ranked, highest first *)
  decided : decided list;
  guarantees : Guarantees.t list;  (** unstated guarantees, most useful first *)
  depth : int;
}

val ask :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?depth:int ->
  ?proof_timeout_ms:int ->
  ?budget_ms:int ->
  ?guarantee_budget_ms:int ->
  ?marked:string list ->
  ?recorded:(string * bool) list ->
  ?observed:Observed.observation list ->
  Ears.Ast.spec ->
  result
(** [ask spec] generates and answers the questions of a type-correct spec. [marked] are states to
    ask the after-state questions about besides the terminal ones; [recorded] the recorded answers,
    by key ([true]: "yes"); [observed] the states of a production log, whose facts are guarantee
    candidates ({!Guarantees.find}). Bounded model checking searches [depth] steps (default
    {!Smt.Bmc.default_depth}); Spacer gets [proof_timeout_ms] per question (default 1 s), all of
    them together [budget_ms] (default 10 s), and unstated guarantees [guarantee_budget_ms] (default
    5 s; 0: none). *)

val fresh_ids : Ears.Ast.spec -> int -> string list
(** [n] fresh rule IDs for suggested rules, in the spec's style: the prefix most of its rules use
    and numbers after its highest. *)

val suggested_rule : id:string -> question -> string option
(** The rule that forbids what the question asks about, as rule text with the given ID; [None] for
    monotonicity. *)

type temporal_guarantee = {
  keys : string list;  (** the questions it answers *)
  pattern : Ears.Ast.pattern;
}

val temporal_guarantees : result -> temporal_guarantee list
(** The unstated temporal guarantees: what the questions about the states after a terminal or marked
    state, and about a command emitted twice, prove never happens, as temporal rules, in the order
    of the questions. The commands never emitted after one state are one rule. *)

val temporal_rule : id:string -> temporal_guarantee -> string
(** The guarantee as rule text with the given ID. *)
