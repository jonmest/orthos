open Ears.Ast

type value =
  | VInt of int
  | VBool of bool
  | VString of string
  | VState of string
  | VEnum of string
  | VSet of value list
  | VMap of (value * value) list

(* Sets and Maps are unordered: the canonical form sorts elements (and map
   entries by key) recursively, so structural equality on it is semantic *)
let rec canonical = function
  | (VInt _ | VBool _ | VString _ | VState _ | VEnum _) as v -> v
  | VSet xs -> VSet (List.sort_uniq compare (List.map canonical xs))
  | VMap kvs ->
      VMap
        (List.sort_uniq
           (fun (k1, _) (k2, _) -> compare k1 k2)
           (List.map (fun (k, v) -> (canonical k, canonical v)) kvs))

let equal_value a b = canonical a = canonical b

type call = { fn : string; args : value list; result : value }

type trace_state = {
  index : int;
  fields : (string * value) list;
  emitted : string list;
  calls : call list;  (** the pure-function calls that led to the state *)
}

(* The results of pure-function calls replay evaluates a spec with: the
   functions it declares, and the calls a trace recorded *)
type calls = { declared : string list; made : call list }

(* Values replay cannot compute; everything else that can go wrong
   evaluating a type-checked spec over decoded values is impossible *)
type eval_error =
  | IntOverflow of { expr : expr; left : int; right : int }
  | MissingKey of { expr : expr; key : value }
  | MissingCall of { expr : expr; args : value list }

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

(* What a recorded call breaks *)
and broken = Requires of expr | Ensures of expr | Impure of value

type verify_summary = { states_checked : int; transitions_checked : int }

let rec string_of_value = function
  | VInt n -> string_of_int n
  | VBool b -> string_of_bool b
  | VString s -> Printf.sprintf "%S" s
  | VState s | VEnum s -> s
  | VSet xs -> "{" ^ String.concat ", " (List.map string_of_value xs) ^ "}"
  | VMap kvs ->
      "{"
      ^ String.concat ", "
          (List.map (fun (k, v) -> string_of_value k ^ ": " ^ string_of_value v) kvs)
      ^ "}"

let string_of_eval_error = function
  | IntOverflow { expr; left; right } ->
      Printf.sprintf "`%s` overflows: %d and %d leave the 63-bit Int range replay supports"
        (string_of_expr expr) left right
  | MissingKey { expr; key } ->
      Printf.sprintf "`%s` reads key %s, which the trace's map does not hold" (string_of_expr expr)
        (string_of_value key)
  | MissingCall { expr; args } ->
      Printf.sprintf "`%s` is a call with arguments (%s) the trace does not record"
        (string_of_expr expr)
        (String.concat ", " (List.map string_of_value args))

let string_of_call { fn; args; result } =
  Printf.sprintf "%s(%s) = %s" fn
    (String.concat ", " (List.map string_of_value args))
    (string_of_value result)

(* What went wrong, without where; [string_of_violation] adds the place *)
let describe = function
  | UnknownState { state_name; _ } -> Printf.sprintf "undeclared state %S" state_name
  | NotInitial { reason; _ } -> "not a valid initial state: " ^ reason
  | InvariantViolation { rule_id; _ } -> Printf.sprintf "invariant [%s] violated" rule_id
  | ForbiddenEmission { rule_id; state_name; command; _ } ->
      Printf.sprintf "[%s] forbids emitting %s while in %s" rule_id command state_name
  | IllegalTransition { from_state; to_state; emitted; _ } ->
      Printf.sprintf "no matching rule allows %s -> %s emitting [%s]" from_state to_state
        (String.concat ", " emitted)
  | IllegalMigration { from_state; to_state; reason; _ } ->
      Printf.sprintf "illegal migration %s -> %s: %s" from_state to_state reason
  | EvalError { rule_id; error; _ } ->
      Printf.sprintf "cannot evaluate [%s]: %s" rule_id (string_of_eval_error error)
  | ContractViolation { call; broken = Requires clause; _ } ->
      Printf.sprintf "the call %s breaks the requires `%s` of %s" (string_of_call call)
        (string_of_expr clause) call.fn
  | ContractViolation { call; broken = Ensures clause; _ } ->
      Printf.sprintf "the call %s breaks the ensures `%s` of %s" (string_of_call call)
        (string_of_expr clause) call.fn
  | ContractViolation { call; broken = Impure other; _ } ->
      Printf.sprintf
        "the call %s is not pure: the trace also records the result %s for the same arguments"
        (string_of_call call) (string_of_value other)
  | ParseError msg -> msg

let string_of_violation v =
  match v with
  | UnknownState { state_index; _ }
  | NotInitial { state_index; _ }
  | InvariantViolation { state_index; _ }
  | ForbiddenEmission { state_index; _ }
  | EvalError { state_index; _ }
  | ContractViolation { state_index; _ } ->
      Printf.sprintf "State #%d: %s" state_index (describe v)
  | IllegalTransition { from_index; to_index; from_state; to_state; emitted } ->
      Printf.sprintf
        "Transition #%d -> #%d (%s -> %s, emitted=[%s]): no matching rule allows this transition"
        from_index to_index from_state to_state (String.concat ", " emitted)
  | IllegalMigration { from_index; to_index; from_state; to_state; reason } ->
      Printf.sprintf "Migration #%d -> #%d (%s -> %s): %s" from_index to_index from_state to_state
        reason
  | ParseError msg -> "Trace parse error: " ^ msg

let located_of_violation ~spec_file ~trace_file (spec : spec) v : Ears.Report.located =
  let open Ears.Finding in
  let rule_line id =
    if id = initial_id then Some spec.initial.init_line
    else List.find_map (fun (r : rule) -> if r.id = id then Some r.line else None) spec.rules
  in
  let about_rule kind ~trace rule_id =
    {
      Ears.Report.file = spec_file;
      finding = make ?line:(rule_line rule_id) ~trace Error kind [ rule_id ] (describe v);
    }
  in
  match v with
  | UnknownState { state_index; _ } ->
      {
        file = trace_file;
        finding = make ~trace:(At_state state_index) Error TraceUnknownState [] (describe v);
      }
  | NotInitial { state_index; _ } ->
      about_rule TraceNotInitial ~trace:(At_state state_index) initial_id
  | InvariantViolation { state_index; rule_id } ->
      about_rule TraceInvariantViolation ~trace:(At_state state_index) rule_id
  | ForbiddenEmission { state_index; rule_id; _ } ->
      about_rule TraceForbiddenEmit ~trace:(At_state state_index) rule_id
  | IllegalTransition { from_index; to_index; _ } ->
      {
        file = trace_file;
        finding =
          make
            ~trace:(At_step { from_state = from_index; to_state = to_index })
            Error TraceIllegalTransition [] (describe v);
      }
  | IllegalMigration { from_index; to_index; _ } ->
      {
        file = trace_file;
        finding =
          make
            ~trace:(At_step { from_state = from_index; to_state = to_index })
            Error TraceIllegalMigration [] (describe v);
      }
  | EvalError { state_index; rule_id; error } ->
      let kind =
        match error with
        | IntOverflow _ -> TraceIntOverflow
        | MissingKey _ -> TraceMissingKey
        | MissingCall _ -> TraceMissingCall
      in
      about_rule kind ~trace:(At_state state_index) rule_id
  | ContractViolation { state_index; call; _ } ->
      {
        file = spec_file;
        finding =
          make
            ?line:(Option.map (fun (f : fn_decl) -> f.fn_line) (find_fn call.fn spec))
            ~trace:(At_state state_index) Error TraceContractViolation [] (describe v);
      }
  | ParseError _ ->
      { file = trace_file; finding = make ~trace:Whole_trace Error InvalidTrace [] (describe v) }

let find_state_field_name (spec : spec) : string = Model.Ir.find_state_field_name spec.fields
