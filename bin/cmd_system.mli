(** Commands over [.system] files. *)

val lint_system :
  depth:int -> proof:Lint_run.proof_time -> require_proof:bool -> Report.report -> string -> int
(** Lint a system file; the exit status. *)
