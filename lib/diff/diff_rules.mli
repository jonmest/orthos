val find_rule : Ears.Ast.spec -> string -> Ears.Ast.rule option

type event_rule = {
  id : string;
  event : string;
  guard : Ears.Ast.expr option;
  outcome : Ears.Ast.outcome;
}

val event_rules : Ears.Ast.spec -> event_rule list

val fields_read :
  Diff_query.env -> ?event:string -> status:bool -> Ears.Ast.expr list -> string list

val match_rules : Diff_query.env -> Diff_types.rule_change list
