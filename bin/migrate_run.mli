(** Solving a loaded migration. *)

val solve :
  depth:int ->
  require_proof:bool ->
  Lint_run.proof_time ->
  Load.loaded_migration ->
  Migrate.result option
(** The solver's result, or [None] when a static error leaves expressions that cannot be lowered. *)

val findings : Load.loaded_migration -> Migrate.result option -> Ears.Finding.finding list
(** The migration's static findings followed by the solver's. *)

val check_loaded_migration :
  depth:int ->
  Lint_run.proof_time ->
  Load.loaded_migration ->
  Ears.Migration_plan.t * Ears.Finding.finding list * Migrate.result option
(** The plan, all its findings, and the solver's result (without [--require-proof]). *)
