(** Argument samples for checking a [pure fn] implementation against its contract: Z3-synthesized
    boundary vectors that satisfy [requires] first, followed by deduplicated Cartesian samples from
    {!Model.Ir.samples}. *)

val for_fn : Model.Ir.model -> Ears.Ast.fn_decl -> Ears.Ast.expr list list
