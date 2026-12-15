(** The identifiers a piece of generated TypeScript reads.

    What a module imports, the helpers it defines and the parameters a function names follow from
    the code they serve. Read off that code, none can be missing (the module would not compile) or
    left over (a linter would refuse it). *)

type t

val read_by : Layout.t -> t
(** The identifiers read by the code: not the members of a value ([x.name]), the names declared or
    used as keys ([name:]), nor the words of strings and comments. A shorthand property ([{ name }])
    reads [name]. *)

val mem : t -> string -> bool

val parameter : t -> string -> string
(** The name of a function's parameter, given what its body reads: [name], or [_name] for one it
    does not read. A function that others call by position keeps the parameter; the underscore tells
    compilers and linters that this is intended. *)
