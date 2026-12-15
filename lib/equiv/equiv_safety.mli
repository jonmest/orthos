(** Obligation 5: the new spec reads no Map key or computes no Int sum the old one does not. *)

val runtime_safety : Equiv_env.env -> Ears.Ast.signature list -> unit
