val payload_of : Ast_core.spec -> string -> (string * Ast_core.ty) list
(** The fields a state declares in its payload, in declaration order; none for a state without one
*)

val has_payloads : Ast_core.spec -> bool

val is_payload_field : Ast_core.spec -> string -> bool
(** The field is declared in some state's payload, not in the entity *)

val field_states : Ast_core.spec -> string -> string list
(** The states whose payload declares the field, in declaration order *)

val field_scope : Ast_core.spec -> string -> string list option
(** Where a field exists: [None] in every state (the status and the entity's fields), or
    [Some states] for a payload field *)

val field_exists_in : Ast_core.spec -> state:string -> string -> bool
(** The field exists in the state *)

val fields_in : Ast_core.spec -> string -> (string * Ast_core.ty) list
(** The fields a state holds, in [fields] order: the status, the entity's fields and the state's
    payload *)

val entity_fields : Ast_core.spec -> (string * Ast_core.ty) list
(** The fields shared by every state: the status and the entity's fields *)

val payload_fields : (string * (string * Ast_core.ty) list) list -> (string * Ast_core.ty) list
(** Each payload field once, at its first declaration *)

val flatten_fields :
  entity:(string * Ast_core.ty) list ->
  (string * (string * Ast_core.ty) list) list ->
  (string * Ast_core.ty) list
(** The flat field list of a spec: the status, the entity's fields, then each payload field at its
    first declaration (a payload field that clashes with an entity field is listed twice, for the
    type checker to report) *)

val pinned_state_in : states:string list -> Ast_core.expr -> string option
(** The state a rule's guard pins the status to: a top-level conjunct [status == S] (or
    [S == status]). A rule pinned to [S] fires only in [S], so it may read [S]'s payload. *)

val pinned_state : Ast_core.spec -> Ast_core.expr -> string option
val guard_pinned_state : Ast_core.spec -> Ast_core.expr option -> string option
val find_enum : string -> Ast_core.spec -> Ast_core.enum_decl option

val enum_values : Ast_core.spec -> string -> string list
(** The values of a declared enum *)

val uses_var : string -> Ast_core.expr -> bool
(** The expression reads the variable somewhere. *)

val calls : Ast_core.expr -> string list
(** The functions and predicates it calls, outermost first, with repeats. *)

val int_literals : Ast_core.expr -> int list
(** Its integer literals, left to right, with repeats. *)

val map_expr : (Ast_core.expr -> Ast_core.expr) -> Ast_core.expr -> Ast_core.expr
(** Rebuild an expression bottom-up, applying [f] to each node *)

val map_spec :
  expr:(Ast_core.expr -> Ast_core.expr) ->
  ty:(Ast_core.ty -> Ast_core.ty) ->
  Ast_core.spec ->
  Ast_core.spec
(** Apply [expr] to every expression and [ty] to every declared type *)

val find_type : string -> Ast_core.spec -> Ast_core.type_decl option

val resolve_type_names : Ast_core.spec -> Ast_core.spec
(** The parser reads [Slot] in a type, and [Slot::A] in an expression, as a sub-machine reference;
    this resolves the names of declared enums and types. Import aliases, enum names and type names
    are distinct (the type checker reports a clash), so nothing else is affected. A type's base is
    resolved too, for the type checker to report a base that is not Int or String. *)

val enum_alike : Ast_core.spec -> Ast_core.spec -> string -> bool
(** The enum is declared in both specs, with the same values in the same order *)

val same_ty : Ast_core.spec -> Ast_core.spec -> Ast_core.ty -> Ast_core.ty -> bool
(** A type of spec [a] and one of spec [b] have the same values. A state-typed value is a state
    name, whichever spec declares it; an enum must be declared alike in both. *)

val same_representation : Ast_core.spec -> Ast_core.spec -> Ast_core.ty -> Ast_core.ty -> bool
(** A value of type [ta] of spec [a] is stored as one of type [tb] of spec [b] is: the same type
    once named types are erased. A record persisted under one reads back under the other (a narrower
    range aside). *)

val terminal_states : Ast_core.spec -> string list
val find_signature : string -> Ast_core.signature list -> Ast_core.signature option

val string_of_signature : Ast_core.signature -> string
(** A declaration as spec text, such as "Fund(amount: Int)" *)

val replies_of : Ast_core.spec -> string -> string list
(** The events declared to answer a command; none when it declares no replies *)

val correlation_of : Ast_core.spec -> string -> string option
(** The field a command's replies are correlated by, if it declares one *)

val correlated : Ast_core.spec -> (Ast_core.reply_decl * string) list
(** The commands whose replies are correlated, with the key field *)

val correlation_param : Ast_core.spec -> key:string -> reply:string -> string option
(** The param a reply carries the key of a correlated command in: its first param, when it has the
    key's type. [None]: the reply carries no key, so an answer to an earlier attempt cannot be told
    from one to the current attempt. *)

val effects_of : Ast_core.spec -> string -> Ast_core.resource_effect list
(** The resource effects a command declares, in order; none when it declares none *)

val commands_with : Ast_core.spec -> Ast_core.command_role -> string list
(** The commands declared with the role, in declaration order *)

val resources : Ast_core.spec -> string list
(** The resources some command acquires or releases, in first-occurrence order *)

val creation_inputs : Ast_core.spec -> (string * Ast_core.ty) list
(** The fields a new entity is created with: every field but the status, except collections that
    start empty and fields of states other than the initial one. *)

val creation_default : Ast_core.spec -> string -> Ast_core.ty -> Ast_core.expr option
(** The literal a field of {!creation_inputs} takes when a system creates a member without giving
    it: the one the initial predicate pins (a top-level [f == literal], [f] or [not f]), else the
    type's zero (the lower bound of a range type, the initial state, an enum's first value). [None]
    for a collection. The generated system code and the system proofs both use it. *)

val initial_conditions : Ast_core.spec -> (string * Ast_core.expr) list
(** What every valid initial state satisfies, each paired with the ID a violation is reported under:
    the initial predicate, then the invariants that apply in the initial state, in rule order. *)

val guard_states_in : states:string list -> Ast_core.expr option -> string list
(** The declared states a rule with this guard can fire in, in declaration order: a superset of the
    states where the guard is satisfiable, read off its comparisons of [status] with a state (any
    other condition could hold in every state). Every state when the guard says nothing about it. *)

val guard_states : Ast_core.spec -> Ast_core.expr option -> string list

val expr_vars : string list -> Ast_core.expr -> string list
(** The names an expression reads (fields, params, bare state names), in first-occurrence order
    after [acc] *)
