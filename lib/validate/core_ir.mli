(** Target-independent normalized IR of a generated [step(state, event)] function, parsed back from
    target source code for SMT translation validation. Intentionally has no dependency on [Codegen].
*)

type binop = Eq | Neq | Lt | Lte | Gt | Gte | And | Or | Add | Sub | Mul | Div | Mod

type expr =
  | StateTag
  | StateField of string
  | EventParam of string
  | ConfigVar of string
  | IntLit of int
  | BoolLit of bool
  | StringLit of string
  | Index of expr * expr
  | MapUpdate of expr * expr * expr
  | SetIncludes of expr * expr
  | SetAdd of expr * expr
  | SetRemove of expr * expr
  | PureCall of string * expr list
  | Not of expr
  | BinOp of binop * expr * expr
  | NextStateRef

type cmd = { cmd_tag : string; cmd_fields : (string * expr) list }

type outcome =
  | Transitioned of {
      rule : string;
      spread_state : bool;
      target_state : string option;
      updates : (string * expr) list;
      commands : cmd list;
    }
  | Rejected of { rule : string; reason : string }
  | Ignored of { rule : string; reason : string }

type branch = { guard : expr; outcome : outcome }
type event_case = { event : string; branches : branch list }
type step_ir = { cases : event_case list }
