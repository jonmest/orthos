(** [orthos lint]. *)

val run_lint : Report.format -> int -> Lint_run.proof_time -> bool -> string option -> string -> int
