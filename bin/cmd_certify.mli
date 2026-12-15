(** [orthos export --to certificates]: export proof certificates. *)

val run_certify :
  Report.format ->
  int ->
  Lint_run.proof_time ->
  string ->
  string option ->
  bool ->
  string ->
  string ->
  int
(** Arguments: format, depth, proof time, output directory, [--check-with], [--allow-unchecked],
    [--proof-format], spec. *)
