(** [orthos doc --as review] and [orthos diff]. *)

val run_review :
  Report.document_format ->
  int ->
  Lint_run.proof_time ->
  string option ->
  bool ->
  string ->
  string option ->
  int
(** Arguments: format, depth, proof time, [--migration], [--questions], spec, output file. *)

val run_diff :
  Report.document_format ->
  int ->
  Lint_run.proof_time ->
  bool ->
  string option ->
  string option ->
  string ->
  string ->
  string option ->
  int
(** Arguments: format, depth, proof time, [--allow-weakening], [--emit-migration], [--migration],
    old spec, new spec, output file. The status is 1 when the change weakens a safety rule that is
    not allowed, 2 when a spec cannot be loaded. *)
