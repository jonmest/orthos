(** A migration file resolved against the two versions it connects: for every state of the old spec,
    the clauses that move its entities, and for every clause where each field of the new spec gets
    its value.

    Identity is implicit and by name only, never guessed: an old state without a clause that the new
    spec also declares maps to itself (an implicit clause, listed as [MIG-=State]), and a field both
    declare with the same type is carried over. Everything else is explicit: an old field the new
    spec lacks (or types differently) must be dropped, and a new field must be set, unless it is a
    Set or a partial Map, which start empty. A [set] in a clause overrides a global one, which
    overrides the carried value. *)

(** Where a field of the new spec gets its value in a clause. *)
type source =
  | Carried  (** the old field of the same name and type *)
  | Computed of Ast.expr  (** an expression over the old fields *)
  | Host of Ast.expr
      (** [host ensures P]: computed by the shell; [P] reads the field's name as the new value *)
  | Empty  (** a Set or partial Map, which starts empty *)
  | Unset  (** reported as [migration-missing-field]: any value *)

type clause = {
  id : string;  (** the item's ID, or {!implicit_id} of the state *)
  implicit : bool;
  source : string;  (** a state of the old spec *)
  guard : Ast.expr option;  (** over the old fields, as written *)
  target : string;  (** a state of the new spec *)
  fields : (string * source) list;
      (** every field of the new spec but the status, in declaration order *)
  line : int option;  (** of an explicit clause, in the migration file *)
}

type config_change = {
  change_id : string;
  config : string;
  before : Ast.expr;  (** a predicate over [config]: a literal [v] reads [config == v] *)
  after : Ast.expr;
  change_line : int;
}
(** A change of a configuration value the migration comes with ([config c from B to A]): entities
    the old version stored were reached under a value [before] allows (and the old spec's [where]),
    and the migrated ones run under a value [after] allows (and the new spec's [where]). Without
    one, a configuration value keeps its value. In the expressions of the clauses, a changed
    configuration value is the new one. *)

type t = {
  name : string;
  old_spec : Ast.spec;
  new_spec : Ast.spec;
  clauses : clause list;
      (** by old state in declaration order, then in file order; an old state with no clause (and no
          implicit one) has none *)
  dropped : string list;  (** the old fields dropped, in file order *)
  config_changes : config_change list;  (** in file order *)
}

val implicit_id : string -> string
(** ["MIG-=State"]: the ID of a state's implicit identity clause. Rule IDs cannot contain [=], so it
    never clashes with one. *)

val resolve :
  ?old_imports:(string * Ast.spec) list ->
  old_spec:Ast.spec ->
  new_spec:Ast.spec ->
  Migration_ast.t ->
  t * Finding.finding list
(** The plan and its static findings:
    - [unknown-name], [type-mismatch], [invalid-update], [duplicate-declaration] and
      [duplicate-rule-id], as for a spec;
    - [migration-version-mismatch] when the domains differ or the new version is not greater than
      the old one (it may be the same when the migration changes configuration and the two specs are
      the same);
    - [unknown-name], [type-mismatch] and [duplicate-declaration] for a config change of a value
      both specs do not declare alike, a side that reads anything but the value and constants, or a
      value changed twice;
    - [migration-undropped-field], [migration-missing-field];
    - [migration-resurrects-terminal] for a clause from a terminal state to a state the new spec
      does not declare terminal.

    The specs are type-correct; [old_imports] maps the old spec's import aliases to the imported
    specs. *)

val clauses_of : t -> string -> clause list
(** The clauses of an old state, in the order they are tried. *)

val host_values : t -> (clause * string * Ast.expr) list
(** Every [host ensures] value: the clause, the field and [P]. *)
