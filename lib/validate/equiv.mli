(** SMT translation validation: prove that a generated [step(state, event)] function is semantically
    equivalent to its [.orthos] specification for every well-formed state and event. *)

type summary = { events_checked : int; branches_checked : int }

type failure =
  | Parse_error of string
  | Structural_mismatch of string
  | Divergence of { event : string; aspect : string; witness : Ears.Finding.witness option }
  | Unknown of { event : string; aspect : string; reason : string }

val string_of_failure : failure -> string

val validate_ts :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  Ears.Ast.spec ->
  string ->
  (summary, failure) result
(** [validate_ts ~imported_specs spec ts_source] parses [step()] from [ts_source] and validates it
    against [spec]. *)

val validate_rust :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  Ears.Ast.spec ->
  string ->
  (summary, failure) result
(** [validate_rust ~imported_specs spec rust_source] parses [step()] from [rust_source] and
    validates it against [spec]. *)

val validate_ocaml :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  Ears.Ast.spec ->
  string ->
  (summary, failure) result
(** [validate_ocaml ~imported_specs spec ocaml_source] parses [step()] from [ocaml_source] and
    validates it against [spec]. *)
