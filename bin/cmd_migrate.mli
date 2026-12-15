(** [orthos migrate check]. *)

val run_migrate_check :
  Report.format -> int -> Lint_run.proof_time -> bool -> string option -> string -> int
(** Arguments: format, depth, proof time, [--require-proof], [--system], migration file. Status 1 on
    an error finding, 2 when a file cannot be loaded. *)
