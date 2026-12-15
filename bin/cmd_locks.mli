(** [orthos lock] and [orthos lock --check]. *)

val run_check_locks :
  Report.format ->
  int ->
  Lint_run.proof_time ->
  string option ->
  string option ->
  string option ->
  string ->
  int
(** Arguments: format, depth, proof time, [--lock], [--base], [--migration], spec. Status 1 for a
    violated lock, 2 when a check could not be completed. *)

val run_lock :
  int -> Lint_run.proof_time -> string list -> bool -> bool -> string option -> string -> int
(** Arguments: depth, proof time, rule IDs, [--all-safety], [--accept-changes], [--lock], spec. *)
