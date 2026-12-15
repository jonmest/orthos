(** A stable hash of a spec, for generated code and persisted records to say which spec they belong
    to.

    It is the SHA-256 of the spec's {!canonical} form: its normalized syntax tree, which leaves out
    what does not change the spec as written. Comments, whitespace and layout never reach the tree;
    source line numbers, the [version] declaration and the paths of imports are dropped. Everything
    else is covered, as written (before named predicates are inlined): the domain and entity names,
    the import aliases with the states of each imported spec (a sub-machine's value is one of them),
    enums, fields, states, the initial and terminal declarations, events, commands with their
    replies, resource effects and roles ([persists], [irreversible]), the [at-least-once] events,
    constants, configuration values, named predicates (with the constants and predicates linked from
    definitions files, under their qualified names, so that changing a shared definition changes the
    hash of every spec that imports it), and every rule with its ID. So renaming anything,
    reordering declarations or rules, or changing any rule changes the hash; the version is what a
    human bumps to say that a change was deliberate. *)

val canonical : ?imported_states:(string * string list) list -> Ast.spec -> string
(** The canonical text of a spec. [imported_states] maps an import alias to the states of the
    imported spec; an alias without an entry is covered by its name alone. *)

val hash : ?imported_states:(string * string list) list -> Ast.spec -> string
(** ["sha256:<64 lowercase hex digits>"] of {!canonical}. *)

val sha256_hex : string -> string
(** The SHA-256 digest of a string, in lowercase hex. *)
