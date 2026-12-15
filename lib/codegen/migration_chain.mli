(** A validated chain of migration hops ending at the current spec, used by the TS, Rust and OCaml
    code generators to emit frozen version types, [migrateFromV<n>], [MigrationHost], and a chaining
    [restore]. *)

type hop = { old_model : Model.Ir.model; new_model : Model.Ir.model; plan : Ears.Migration_plan.t }

val old_version : hop -> int
val old_hash : hop -> string
val new_version : hop -> int

type host_method = {
  method_name : string;
  field : string;
  field_ty : Ears.Ast.ty;
  hop_old_version : int;
}
(** A host function required on [MigrationHost] to compute a [host ensures] field during a hop. *)

val validate : current:Model.Ir.model -> hop list -> (hop list, string) result
(** Sort and validate that [hops] form a contiguous chain of versions whose hashes match at every
    boundary and whose last hop targets [current]. *)

val host_methods : hop list -> host_method list
(** All host methods required by the chain, in hop order then new-field declaration order. Empty
    when no hop uses [host]. *)

val method_for : host_method list -> old_version:int -> field:string -> string
(** The [MigrationHost] method name for [field] in the hop from [old_version]. *)

val frozen : hop list -> hop list
(** The chain with the named types of every frozen version (all but the current spec, the last hop's
    target) erased to their bases: a core declares only the current spec's named types, so it reads
    an older record's values as plain values and wraps them on the hop into the current version. *)
