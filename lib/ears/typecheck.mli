(** Name resolution and type checking of a parsed spec.

    Z3 lowering and codegen assume a spec without type errors: every name resolves, every expression
    is well-typed, and every rule conforms to the event and command declarations. *)

val check : ?imported_specs:(string * Ast.spec) list -> Ast.spec -> Finding.finding list
(** Errors for unresolved names, type mismatches, signature mismatches, duplicate declarations and
    rule IDs, an initial declaration that names an undeclared state or constrains a Set or Map
    field, a payload field used where its state is not pinned ([field-out-of-state]) and a state
    entered without a value for a field of its payload ([missing-state-field]); warnings for unused
    declarations. [imported_specs] maps import aliases to parsed specs; an alias without an entry
    still resolves, but its states are not checked. *)

val check_definitions : Ast.definitions -> Finding.finding list
(** Errors in a definitions file: its constants and predicates are checked as a spec's, with no
    field, state or event in scope, so each predicate reads only its params, the constants and the
    predicates defined before it. *)

val check_expr :
  ?imported_specs:(string * Ast.spec) list ->
  ?params:(string * Ast.ty) list ->
  ?state:string ->
  ?convert:bool ->
  Ast.spec ->
  ids:string list ->
  line:int ->
  what:string ->
  expected:Ast.ty ->
  Ast.expr ->
  Finding.finding list
(** Errors in an expression written outside the spec's rules (such as a migration's), over the
    spec's fields and predicates and [params] (which shadow fields): unresolved names, ill-typed
    operands, a payload field read outside [state] (the state the expression is evaluated in, when
    it is known), and a type other than [expected], reported as "[what] is [expected], but ...".
    With [convert], a value of another named type (or a plain value) of the same base is [expected]
    too, as where a migration converts a stored value. The findings carry [ids] and [line]. *)

val suggest : string -> string list -> string
(** [" (did you mean X?)"] for the candidate closest to the name, if one is close enough; [""]
    otherwise. *)
