(** The expressions a generated core evaluates, for a backend that needs to know what a spec uses
    before emitting anything (runtime helpers). *)

val evaluated :
  model:Model.Ir.model ->
  migrations:Migration_chain.hop list ->
  (Model.Ir.model * (string * Ears.Ast.ty) list * Ears.Ast.expr) list
(** Every expression the core evaluates, the model's then the migrations': invariants, the initial
    condition, configuration constraints, pure-function contracts, event guards, updates and command
    arguments, and the guards and computed fields of every frozen migration. Each comes with the
    model and the parameter types it is evaluated in. *)
