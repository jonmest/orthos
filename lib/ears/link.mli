(** Linking a spec with the definitions files it imports.

    [import "./compat.orthos" as compat] names a spec (a sub-machine) or a definitions file; only
    loading the file tells which. Linking moves the imports of definitions files from [imports] to
    [uses], and copies each file's constants and predicates into the spec under qualified names
    ([compat::MAX], [compat::fits]), before the spec's own, so that every later stage (type
    checking, elaboration, the hash, the checks and code generation) sees an ordinary spec whose
    qualified predicates are inlined like its own. A spec that imports no definitions file is
    returned unchanged.

    [definitions] maps import aliases to the parsed definitions files, which should be type-checked
    ({!Typecheck.check_definitions}) first. *)

val spec : definitions:(string * Ast.definitions) list -> Ast.spec -> Ast.spec
