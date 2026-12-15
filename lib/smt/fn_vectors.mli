(** Z3-guided boundary input synthesis for [pure fn] contracts.

    Given a pure function's parameters and [requires] clauses, synthesizes concrete argument tuples
    that satisfy [requires] and exercise comparison boundaries, small/literal values, and every
    Bool/enum variant. *)

val synthesize : enums:Ears.Ast.enum_decl list -> Ears.Ast.fn_decl -> Ears.Ast.expr list list
(** [synthesize ~enums f] returns concrete argument tuples (each in [f.fn_params] order, as literal
    expressions) that satisfy [f.fn_requires]. Returns [[]] when [f.fn_params] is empty,
    [f.fn_requires] is unsatisfiable, or an unsupported expression appears. *)
