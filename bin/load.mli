(** Loading specs: parse, link imports, type-check. Every failure is reported through the
    [Report.report] and ends the run with its [load_error] status. *)

val parse_source : Report.report -> string -> Ears.Ast.source

val check_definitions : Report.report -> string -> Ears.Ast.definitions -> Ears.Ast.definitions
(** A definitions file with errors ends the run. *)

val link_definitions : Report.report -> string -> Ears.Ast.spec -> Ears.Ast.spec
(** The spec linked with the definitions files it imports. *)

val parse_file : Report.report -> string -> Ears.Ast.spec
(** A spec file, linked with its definitions. A definitions file ends the run. *)

val imported_specs : Report.report -> string -> Ears.Ast.spec -> (string * Ears.Ast.spec) list
(** The specs [spec] imports, keyed by alias. *)

val load_imports :
  Report.report ->
  string ->
  Ears.Ast.spec ->
  (string * Ears.Ast.spec) list * (string * Ears.Finding.finding list) list
(** The imported specs, and each one's own lint findings keyed by path. *)

val load_checked_spec_and_imports :
  Report.report -> string -> Ears.Ast.spec * (string * Ears.Ast.spec) list
(** The spec and its imports, refusing a spec with type errors. *)

val load_checked_spec : Report.report -> string -> Ears.Ast.spec

val spec_hash : Ears.Ast.spec -> (string * Ears.Ast.spec) list -> string
(** The spec's hash, which covers the states of the specs it imports. *)

type loaded_migration = {
  from_file : string;
  to_file : string;
  old_imports : (string * Ears.Ast.spec) list;
  new_imports : (string * Ears.Ast.spec) list;
  plan : Ears.Migration_plan.t;
  static : Ears.Finding.finding list;
}

val load_migration : Report.report -> string -> loaded_migration
val is_system_file : string -> bool

val print_located : Ears.Report.located list -> unit -> unit
(** Each finding, with the file it is in. *)

val load_system : Report.report -> string -> System.Load.t
(** A system file and the files it imports; a problem in any of them ends the run. *)

val load_checked_system : Report.report -> string -> System.Check.checked
(** A system file that passes its type and shape checks; an error ends the run. *)
