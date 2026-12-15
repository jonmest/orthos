(** Parsing entry points that report syntax and lexer errors as values. *)

type error = { line : int; col : int; message : string }

val spec_of_string : string -> (Ast.spec, error) result
(** A spec; a definitions file is an error. *)

val spec_of_file : string -> (Ast.spec, error) result

val source_of_string : string -> (Ast.source, error) result
(** A spec or a definitions file ([definitions { ... }]). *)

val source_of_file : string -> (Ast.source, error) result

val migration_of_string : string -> (Migration_ast.t, error) result
(** A migration file ([.migrate]). Besides a spec's keywords, [migration], [from], [drop], [field],
    [host] and [ensures] are reserved in it. *)

val migration_of_file : string -> (Migration_ast.t, error) result

val equivalence_of_string : string -> (Equiv_ast.t, error) result
(** An equivalence map file ([.equiv]), for [orthos diff --require equivalent]. Besides a migration
    file's keywords, [equivalence] and [reverse] are reserved in it. *)

val equivalence_of_file : string -> (Equiv_ast.t, error) result

val system_of_string : string -> (System_ast.t, error) result
(** A system file ([.system]). Besides a spec's keywords, [one], [many], [by], [on], [via], [per],
    [create], [step], [it] and [every] are reserved in it, and [x.f] (no space before the dot) reads
    a component's field. *)

val system_of_file : string -> (System_ast.t, error) result

val string_of_error : file:string -> error -> string
(** ["file:line:col: message"] *)
