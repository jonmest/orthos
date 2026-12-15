(** The hardening worklist ([orthos harden], ADV-01, FIND-06): everything Orthos found that the spec
    does not pin down, as one list ordered by what each item settles.

    - Suggested rules: the unstated guarantees and temporal guarantees ({!Lint.Questions}), true of
      the spec, each with the surviving mutants it kills. A rule kills a survivor when the mutant's
      run of the survivor's path (the path, with the mutant's last step) breaks it: a concrete
      witness, so the kill is certain (a rule may kill more than this shows).
    - The survivors no suggested rule kills: each a question (is the spec's step or the mutant's
      right?), to pin with a scenario ([orthos harden --only mutants --capture]) or answer by
      changing the rule.
    - The surprising "yes" answers to the questions, and the proved simplifications.

    The score after the suggestions is what adding them all would give: the point the loop of adding
    them and running mutation again reaches, computed at once. *)

type rule = {
  id : string;
  text : string;  (** the rule, ready to paste *)
  kills : Lint.Mutate.result_entry list;  (** the survivors it kills *)
}

type t = {
  spec : Ears.Ast.spec;
  questions : Lint.Questions.result;
  surprising : Lint.Questions.question list;  (** answered yes, and not settled *)
  mutation : Lint.Mutate.report;
  rules : rule list;  (** the suggestions that kill a survivor, most kills first *)
  left : Lint.Mutate.result_entry list;  (** survivors no suggested rule kills *)
  simplification : Spec_equiv.Simplify.report;
}

val analyse :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?extra_kill:(Ears.Ast.spec -> string option) ->
  ?recorded:(string * bool) list ->
  ?marked:string list ->
  depth:int ->
  max_mutants:int ->
  Ears.Ast.spec ->
  t
(** [extra_kill] (scenarios), [recorded] (the questions' recorded answers) and [marked] (states to
    ask the after-state questions about) as for {!Lint.Mutate.run} and {!Lint.Questions.ask}. *)

val kills : Ears.Ast.spec -> Ears.Ast.rule -> Lint.Mutate.result_entry -> bool
(** The survivor's mutant breaks the rule (an invariant or a temporal absence) on its path. *)

val score_after : t -> int * int
(** Killed and counted (not equivalent) mutants once every suggested rule is added. *)

val to_text : t -> string
val to_json : t -> Yojson.Safe.t
