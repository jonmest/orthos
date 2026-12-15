(** Lowering system expressions into the product's vocabulary, and checking their types. *)

val lower : Check_ctx.ctx -> Check_ctx.scope -> Ears.Ast.expr -> Ears.Ast.expr

val typed :
  Check_ctx.ctx -> Check_ctx.scope -> what:string -> expected:Ears.Ast.ty -> Ears.Ast.expr -> unit

type facts = (string * string list) list
(** For each component, the states an expression pins its status to. *)

val meet : facts -> facts -> facts
val when_true : Check_ctx.ctx -> Ears.Ast.expr -> facts

val expression :
  Check_ctx.ctx ->
  Check_ctx.scope ->
  ?facts:facts ->
  what:string ->
  expected:Ears.Ast.ty ->
  Ears.Ast.expr ->
  Ears.Ast.expr
(** [lower], with the state-scoped fields pinned and the type checked. *)

val quantifiers : Ears.Ast.expr -> (Ears.Ast.quantifier * string * string) list

val no_quantifier :
  Check_ctx.ctx -> ids:string list -> line:int -> where:string -> Ears.Ast.expr -> unit
(** S3: a quantifier is only allowed where the rule's shape permits one. *)
