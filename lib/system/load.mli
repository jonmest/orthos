(** Loading a system file: the file itself, and the member specs and definitions files it imports,
    resolved next to it. Each member spec is linked with the definitions files it imports and
    type-checked on its own. *)

type t = {
  file : string;
  system : Ears.System_ast.t;
  members : (string * Ears.Ast.spec) list;  (** by import alias, linked *)
  definitions : (string * Ears.Ast.definitions) list;  (** by import alias *)
}

type outcome = { loaded : t option; findings : Ears.Report.located list }
(** [loaded] is [None] when a file does not parse, an import is missing, or a member spec or
    definitions file has errors; [findings] then says which, located in the file it is about. *)

val load : ?text:string -> string -> outcome
(** Load the system file at [file], or [text] as if it were that file (its imports are still read
    from disk, next to [file]). Never raises. *)
