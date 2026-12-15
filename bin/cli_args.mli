(** Command-line arguments shared by more than one command group. *)

val format_arg : Report.format Cmdliner.Term.t
(** [--format text|json]. *)

val depth_arg : int Cmdliner.Term.t
(** [--depth N], the bound of bounded model checking. *)

val proof_time_arg : Lint_run.proof_time Cmdliner.Term.t
(** [--proof-timeout], [--bmc-budget] and [--proof-budget], read in seconds. *)

val require_proof_arg : bool Cmdliner.Term.t
(** [--require-proof]. *)

val spec_file_arg : string Cmdliner.Term.t
(** The spec file, the first positional argument. *)

val out_file_arg : string option Cmdliner.Term.t
(** [-o FILE]. *)
