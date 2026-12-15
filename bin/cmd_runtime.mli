(** Commands over runtime evidence: traces, event streams and logs. *)

val run_verify :
  Report.format ->
  string option ->
  string option ->
  string option ->
  string list ->
  int option ->
  string option ->
  int
(** [orthos verify]: format, spec, migration, batch path, [--max-wait]s, [--now-ms], trace. *)

val run_monitor : Report.format -> string option -> string list -> string -> int
(** [orthos verify --follow]: format, input stream ([None] or ["-"] is stdin), [--max-wait]s, spec.
*)

val run_mine : Report.format -> string option -> string option -> string option -> string -> int
(** [orthos mine]: format, domain name, output file, [--against] spec, JSONL input. With a spec, the
    log against it (FIND-04): exits 1 when production did something the spec forbids. *)
