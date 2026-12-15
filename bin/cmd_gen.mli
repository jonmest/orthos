(** [orthos gen]: generate a Sans-I/O core from a spec or a [.system] file. *)

val run_gen :
  Report.format ->
  string ->
  string ->
  string option ->
  string option ->
  bool ->
  bool ->
  bool ->
  string list ->
  bool ->
  bool ->
  int
(** Arguments in command-line order: format, input, target, [-o], [--out-dir], [--with-tests],
    [--check], [--validate], [--migration]s, [--ts-number], [--ts-camel-case]. Returns the exit
    status. *)
