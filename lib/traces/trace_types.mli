type value =
  | VInt of int
  | VBool of bool
  | VString of string
  | VState of string
  | VEnum of string
  | VSet of value list
  | VMap of (value * value) list

val canonical : value -> value
val equal_value : value -> value -> bool

type call = { fn : string; args : value list; result : value }

type trace_state = {
  index : int;
  fields : (string * value) list;
  emitted : string list;
  calls : call list;
}

type calls = { declared : string list; made : call list }

type eval_error =
  | IntOverflow of { expr : Ears.Ast.expr; left : int; right : int }
  | MissingKey of { expr : Ears.Ast.expr; key : value }
  | MissingCall of { expr : Ears.Ast.expr; args : value list }

type violation =
  | UnknownState of { state_index : int; state_name : string }
  | NotInitial of { state_index : int; reason : string }
  | InvariantViolation of { state_index : int; rule_id : string }
  | ForbiddenEmission of {
      state_index : int;
      rule_id : string;
      state_name : string;
      command : string;
    }
  | IllegalTransition of {
      from_index : int;
      to_index : int;
      from_state : string;
      to_state : string;
      emitted : string list;
    }
  | IllegalMigration of {
      from_index : int;
      to_index : int;
      from_state : string;
      to_state : string;
      reason : string;
    }
  | EvalError of { state_index : int; rule_id : string; error : eval_error }
  | ContractViolation of { state_index : int; call : call; broken : broken }
  | ParseError of string

and broken = Requires of Ears.Ast.expr | Ensures of Ears.Ast.expr | Impure of value

type verify_summary = { states_checked : int; transitions_checked : int }

val string_of_value : value -> string
val string_of_eval_error : eval_error -> string
val string_of_violation : violation -> string

val located_of_violation :
  spec_file:string -> trace_file:string -> Ears.Ast.spec -> violation -> Ears.Report.located

val find_state_field_name : Ears.Ast.spec -> string
