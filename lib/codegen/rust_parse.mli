(** Reading a raw persisted record into a state: the raw form of each type and the code that parses
    it, pushing every error found. *)

val raw_ty : Ears.Ast.ty -> string
(** The raw form of a value: what a shell's storage layer fills in without knowing the spec. *)

val model_uses_require_field : Model.Ir.model -> bool
(** Whether parsing reads a plain field through [require_field]. *)

val parse_raw_body : state_struct:string -> model:Model.Ir.model -> Layout.t
(** The body of a function that turns a [Raw] record into a state, or [None] after pushing the
    errors to [errors]. *)
