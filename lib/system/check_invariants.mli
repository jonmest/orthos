(** The type and shape checks of a system invariant: a property of every member or of every two, or
    a cap, [count(m in P [on p] where phi) <= c] with [c] at most 3. Aggregates in any other place
    are findings. *)

val check : Check_ctx.ctx -> Ears.System_ast.invariant -> Check_types.invariant option
(** The checked invariant, or [None] after reporting why it is not one. *)
