(** What the checks share: the context and scope they carry, and where findings are reported. *)

val builtin_types : string list
val builtin_functions : string list

type ctx = {
  spec : Ast.spec;
  imported : (string * Ast.spec) list;
  aliases : string list;
  report : ids:string list -> line:int option -> Finding.kind -> string -> unit;
}

type scope = {
  ids : string list;
  line : int option;
  params : (string * Vty.vty) list;
  callable : Ast.predicate list;
  defining : string option;
  pinned : string option;
  admitted : string list;
  context : string;
  closed : string option;
  visible : string list;
  in_contract : bool;
}

val top : scope
val rule_scope : ctx -> Ast.rule -> scope
val find_predicate : string -> Ast.predicate list -> Ast.predicate option
val earlier_predicates : Ast.spec -> Ast.predicate -> Ast.predicate list
val predicate_fields : Ast.spec -> Ast.predicate -> String.t list
val error : ctx -> scope -> Finding.kind -> ('a, unit, string, unit) format4 -> 'a
val check_in_state : ctx -> scope -> string -> unit
val constant_ty : Ast.spec -> string -> Vty.vty option
val resolve_state : ctx -> scope -> string -> unit
val show : string list -> string
val duplicates : 'a list -> 'a list
val split_dotted_field : string -> (string * string) option
