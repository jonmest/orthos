type enum_sort = { sort : Z3.Sort.sort; values : (string * Z3.Expr.expr) list }
type names = { prefix : string; own_fields : string list; own_params : (string * string) list }

type t = {
  ctx : Z3.context;
  spec : Ears.Ast.spec;
  imported_specs : (string * Ears.Ast.spec) list;
  enums : (string * enum_sort) list;
  numbering : string list;
  names : names;
  resources : string list;
  effects : string -> Ears.Ast.resource_effect list;
  monitors : (string * Ears.Ast.pattern) list;
  correlations : correlation list;
  config_changes : (string * Ears.Ast.expr) list;
  fns : (string * fn_term) list;
  contract_fns : fn_term list;
}

and fn_term = { decl : Z3.FuncDecl.func_decl; formals : Z3.Expr.expr list; contract : Z3.Expr.expr }

and correlation = {
  command : string;
  key : string;
  key_ty : Ears.Ast.ty;
  key_position : int;
  answers : (string * string option) list;
}

val create_without_fns :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?obligations:bool ->
  ?temporal:bool ->
  ?correlation:bool ->
  Ears.Ast.spec ->
  t

val create_pair_without_fns :
  ?old_imports:(string * Ears.Ast.spec) list ->
  ?new_imports:(string * Ears.Ast.spec) list ->
  ?obligations:bool ->
  ?config_changes:(string * Ears.Ast.expr * Ears.Ast.expr) list ->
  Ears.Ast.spec ->
  Ears.Ast.spec ->
  t * t

val context : t -> Z3.context
val spec : t -> Ears.Ast.spec
val shares_field : t -> string -> bool
val own_symbol : t -> string -> string
val param_symbol : t -> event:string -> string -> string
val enum_sort : t -> string -> enum_sort
val enum_value : t -> string -> string -> Z3.Expr.expr
val sort_of_ty : t -> Ears.Ast.ty -> Z3.Sort.sort
val enum_values : t -> string -> Z3.Expr.expr list
val int : t -> int -> Z3.Expr.expr
val state_value : t -> string -> Z3.Expr.expr
val qual_state_value : t -> string -> string -> Z3.Expr.expr
val absent_status : t -> Z3.Expr.expr
