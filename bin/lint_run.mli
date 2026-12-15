(** Linting a spec with its imports, shared by the commands that need a clean spec before they do
    their own work. *)

type proof_time = { bmc_budget_ms : int; per_rule_ms : int; budget_ms : int }
(** How long Spacer may try unbounded proofs, and bounded model checking may run: per safety rule,
    and for all of them together. *)

val default_proof_time : proof_time

val assumed_contracts : Ears.Ast.spec -> (string * string list) list
(** What each safety rule's evidence assumes: the contracts of the pure functions its proof relies
    on. *)

val lint_with :
  depth:int ->
  proof_time ->
  imported_specs:(string * Ears.Ast.spec) list ->
  Ears.Ast.spec ->
  Lint.Z3_check.result

val proof_findings :
  require_proof:bool ->
  ?findings:Ears.Finding.finding list ->
  Ears.Finding.evidence list ->
  Ears.Finding.finding list
(** [--require-proof]: the errors for evidence that is only bounded. Empty without [require_proof].
*)

val report_findings :
  Report.report ->
  file:string ->
  (string * Ears.Finding.finding list) list ->
  Ears.Finding.finding list ->
  bool
(** Report imported specs' errors, then the spec's own findings with errors first. Returns true when
    any error was reported. *)

val lint_spec :
  ?depth:int ->
  ?proof:proof_time ->
  ?require_proof:bool ->
  Report.report ->
  string ->
  (Ears.Ast.spec * Ears.Finding.finding list * Ears.Finding.evidence list option, int) result
(** Lint a spec and its imports, reporting the findings: the spec, its findings and evidence, or the
    exit code when there were errors. *)
