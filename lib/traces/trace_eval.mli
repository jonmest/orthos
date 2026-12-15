val eval_expr :
  ?calls:Trace_types.calls ->
  states:string list ->
  env:(string * Trace_types.value) list ->
  Ears.Ast.expr ->
  (Trace_types.value, Trace_types.eval_error) result

val eval_bool :
  ?calls:Trace_types.calls ->
  states:string list ->
  env:(string * Trace_types.value) list ->
  Ears.Ast.expr ->
  (bool, Trace_types.eval_error) result

val for_all_ok : ('a -> (bool, 'b) result) -> 'a list -> (bool, 'b) result
val mentions_any_var : string list -> Ears.Ast.expr -> bool
val split_conjuncts : Ears.Ast.expr -> Ears.Ast.expr list
val same_set : String.t list -> String.t list -> bool
val get_state_name : state_field:string -> Trace_types.trace_state -> string
