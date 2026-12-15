(** The imports of a module of generated TypeScript, which follow from the code it holds. *)

type source
(** A module that generated code imports from, with the names it exports. *)

val types_module : from:string -> Model.Ir.model -> source
(** [types.ts] of the modular layout: the types, the named types' constructors and [SPEC]. *)

val core_module : from:string -> Model.Ir.model -> source
(** [core.ts] of the modular layout: the functions. *)

val single_file : from:string -> Model.Ir.model -> source
(** A core in one file, or the [index.ts] of a modular one: both of the above. *)

val importing : mode:Ts_syntax.mode -> source list -> Layout.t -> Layout.t
(** The code as a module of its own: the imports of the names it reads, the code, and the
    {!Ts_helpers} it calls. *)
