(** Rust expressions of system rules: guards, keys and arguments over the members' states. *)

(** What a name bound by a quantifier or a [step every] stands for. *)
type binding =
  | Raw_expr of string * Ears.Ast.ty option
  | Member_ref of {
      state_expr : string;
      key_expr : string option;
      mod_name : string;
      sp : Ears.Ast.spec;
    }

type context = {
  sys : Ears.System_ast.t;
  loaded : System.Load.t;
  ev_params : (string * Ears.System_ast.param) list;
  helpers : Rust_operators.Helper.t list ref;
      (** the arithmetic helpers the expressions emitted so far call: the step defines them *)
}

val emit_expr : context -> bound:(string * binding) list -> Ears.Ast.expr -> string
(** The Rust expression for [e], with [bound] names in scope. *)

val is_string_ref_like : context -> bound:(string * binding) list -> Ears.Ast.expr -> bool
(** Whether the expression is a borrowed string, so it needs [String::from] to be owned. *)
