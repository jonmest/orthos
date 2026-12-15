(** Obligation 4: from every state of the basis, both steps give the same outcome. *)

type event_input = {
  event : string;
  params : Smt.Symbolic.params;
  param_tys : (string * Ears.Ast.ty) list;
  well_formed : Z3.Expr.expr;
}

val event_input : Equiv_env.env -> Ears.Ast.signature -> event_input
val steps : Equiv_env.env -> event_input -> unit

val event_rules :
  Ears.Ast.spec -> string -> (Ears.Ast.rule * Ears.Ast.expr option * Ears.Ast.outcome) list
(** The event-driven rules of an event, with their guards and outcomes, in rule order. *)

val guard_of :
  Equiv_env.env ->
  Smt.Symbolic.t ->
  Smt.Symbolic.state ->
  Smt.Symbolic.params ->
  Ears.Ast.expr option ->
  Z3.Expr.expr
(** A rule's guard as a formula; true when there is none. *)

val params_witness : Equiv_env.env -> Z3.Model.model -> event_input -> Ears.Finding.witness
