(** What the checks hand to the proofs. *)

(** What a system rule does to one component. *)
type target =
  | Created of {
      comp : string;
      values : (string * Ears.Ast.expr) list;
      step : (string * Ears.Ast.expr list) option;
    }
  | Stepped of { comp : string; event : string; args : Ears.Ast.expr list }
  | Stepped_every of { comp : string; event : string; args : Ears.Ast.expr list }

type rule = {
  source : Ears.System_ast.rule;
  selection : Ears.Ast.expr list;
  acceptance : (string * Ears.Ast.expr) list;
  selectable : bool;
  addressing : (string * Ears.Ast.expr) list;
  targets : target list;
}

type accumulator = {
  acc : string;
  counted : string;
  per_parent : bool;
  condition : Ears.Ast.expr;
  value : Ears.Ast.expr;
}

type shape = One | Two | Cap of { bound : int; per_parent : bool } | Aggregate of accumulator list

type invariant = {
  inv : Ears.System_ast.invariant;
  pop : string;
  shape : shape;
  holds : Ears.Ast.expr;
}

type checked = { product : Product.t; rules : rule list; invariants : invariant list }
