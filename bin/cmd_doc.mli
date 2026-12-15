(** Commands that write a document about a spec. *)

val run_doc : string -> string option -> int
(** [orthos doc]: spec, output file. *)

val run_viz : string -> string option -> int
(** [orthos doc --as diagram]: spec, output file. *)

val run_report :
  Report.document_format -> int -> Lint_run.proof_time -> bool -> string -> string option -> int
(** [orthos doc --as assurance]: format, depth, proof time, [--no-validate], spec, output file. *)

val run_publish : string -> string option -> string -> int
(** [orthos export --to openapi]: contract format name, output file, spec. *)
