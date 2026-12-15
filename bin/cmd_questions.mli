(** [orthos harden --only questions] and the question loop [review] shares. *)

val load_answers : Report.report -> answers_file:string -> spec_file:string -> Reports.Answers.t
(** The answers recorded for a spec in [answers_file], or none yet; aborts if the file is invalid.
*)

val ask_questions :
  Report.report ->
  depth:int ->
  Lint_run.proof_time ->
  imported_specs:(string * Ears.Ast.spec) list ->
  ?after:string list ->
  ?log:string ->
  answers_file:string ->
  spec_file:string ->
  Ears.Ast.spec ->
  Reports.Answers.t * Lint.Questions.result
(** The questions about a spec, with the answers recorded in [answers_file] and the states marked
    there or with [after]; the states of the production [log] (JSONL) add guarantee candidates. *)

val run_questions :
  Report.format ->
  int ->
  Lint_run.proof_time ->
  bool ->
  string list ->
  string list ->
  string option ->
  string option ->
  string ->
  int
(** Arguments: format, depth, proof time, [--all], [--after]s, [--accept]s, [--answers], [--log],
    spec. *)
