(** The spec's operators in TypeScript, shared by the member cores and the system steps, so that
    both compute what the proofs assume. *)

val infix : Ears.Ast.binop -> (string * int * int) option
(** The TypeScript operator and the precedence each operand needs; [None] for [Implies] (rewritten
    to [or]) and for [Div] and [Mod] (see {!euclidean}). *)

val euclidean : Ears.Ast.binop -> string option
(** The runtime helper ([intDiv], [intMod]) that computes [Div] or [Mod] as Euclidean division, as
    Z3 does. *)

val precedence : Ears.Ast.expr -> int
(** How tightly the expression's TypeScript binds: 0 for [||], up to 6 for an atom or a call. *)
