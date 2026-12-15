type transition_rule = {
  rule_id : string;
  params : string list;
  guard : Ears.Ast.expr option;
  target : Ears.Ast.target;
  updates : (string * Ears.Ast.expr) list;
  commands : string list;
}

val verify_trace :
  Ears.Ast.spec -> string -> (Trace_types.verify_summary, Trace_types.violation list) result

val verify_migration_trace :
  Ears.Migration_plan.t -> string -> (Trace_types.verify_summary, Trace_types.violation list) result
