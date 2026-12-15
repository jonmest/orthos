(** The statements a rule's actions turn into: creating a member, stepping one or every instance of
    a population, and rejecting. *)

type scope = {
  ctx : System_rust_ctx.t;
  ex : System_rust_expr.context;
  rule_id : string;
  multi : bool;  (** the rule has several actions, so its locals are numbered *)
}
(** What the actions of one rule share. *)

val layout : scope -> idx:int -> Ears.System_ast.action -> Layout.t
(** The action at position [idx] of its rule. *)

val reject : scope -> string -> Layout.t
(** [return Rejected], given the Rust expression of its reason. *)

val ignore_ : scope -> string -> Layout.t
(** [return Ignored] with a reason. *)
