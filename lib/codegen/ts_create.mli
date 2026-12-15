(** [create]: the initial state from explicit field values. *)

val types : mode:Ts_syntax.mode -> model:Model.Ir.model -> Ears.Ast.initial -> Layout.t
(** The [<Domain>Init] and [<Domain>CreateResult] types. *)

val create_fn : mode:Ts_syntax.mode -> model:Model.Ir.model -> Ears.Ast.initial -> Layout.t
(** [create], validated against the initial declaration and the invariants of its state. *)
