open Ears
open Ast
module S = System_ast
module P = Product

type target =
  | Created of { comp : string; values : (string * expr) list; step : (string * expr list) option }
  | Stepped of { comp : string; event : string; args : expr list }
  | Stepped_every of { comp : string; event : string; args : expr list }

type rule = {
  source : S.rule;
  selection : expr list;
  acceptance : (string * expr) list;
  selectable : bool;
  addressing : (string * expr) list;
  targets : target list;
}

type accumulator = {
  acc : string;
  counted : string;
  per_parent : bool;
  condition : expr;
  value : expr;
}

type shape = One | Two | Cap of { bound : int; per_parent : bool } | Aggregate of accumulator list
type invariant = { inv : S.invariant; pop : string; shape : shape; holds : expr }
type checked = { product : P.t; rules : rule list; invariants : invariant list }
