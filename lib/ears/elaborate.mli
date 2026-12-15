(** Elaboration: rewrites a type-checked spec into the core language that Z3, code generation and
    trace replay understand. Every call of a named predicate is replaced by the predicate's body
    with the arguments substituted for its params, and the elaborated spec has no predicates. Every
    use of a constant is replaced by its value, and the elaborated spec has no constants.
    Configuration values stay names: they are not known before the system is deployed. Every
    quantifier over an enum ([all v: E (...)], [any v: E (...)]) is expanded into the conjunction or
    disjunction of its body at each value, in declaration order.

    Elaboration is idempotent, so every consumer may apply it to the spec it is given. It assumes a
    spec without type errors. *)

val spec : Ast.spec -> Ast.spec

val expr : Ast.spec -> Ast.expr -> Ast.expr
(** An expression of the spec, elaborated. *)
