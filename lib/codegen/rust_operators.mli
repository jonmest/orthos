(** The spec's operators in Rust, shared by the member cores and the system steps, so that both
    compute what the proofs assume. *)

(** The runtime helpers an operator may need. *)
module Helper : sig
  type t = Int_add | Int_sub | Int_mul | Int_div | Int_mod | Set_eq

  val all : t list
  (** In emission order. *)

  val is_int_arithmetic : t -> bool
  val name : t -> string
  val source : t -> string
end

type shape =
  | Checked_arithmetic of Helper.t
      (** a call of the helper: overflow panics, and division is Euclidean, as in Z3 *)
  | Implication  (** rewritten to [!l || r] *)
  | Infix of string * int * int  (** the operator and the precedence each operand needs *)

val shape : Ears.Ast.binop -> shape
