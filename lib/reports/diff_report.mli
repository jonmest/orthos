(** The semantic diff of two spec versions ([orthos diff]) as a document: Markdown for a pull
    request comment, or JSON for tools and agents. Weakened safety rules come first, since they are
    what a reviewer must not miss. *)

type migration_info = {
  plan : Ears.Migration_plan.t;
  findings : Ears.Finding.finding list;
  checked : Migrate.result option;
}
(** Optional migration check results to include in the "In-flight entities" section of a diff
    report. *)

val to_markdown :
  ?migration:migration_info -> old_file:string -> new_file:string -> Diff.t -> string
(** The Markdown document: a summary line, then the safety, evidence, interface, rule, cell,
    reachability and in-flight entity sections, each with its witness. Sections without changes are
    left out. *)

val version : int
(** The schema version of {!to_json}; changes to the shape bump it, adding fields does not. *)

val to_json :
  ?migration:migration_info -> old_file:string -> new_file:string -> Diff.t -> Yojson.Safe.t
(** The same content as structured data. [ok] is false when the change weakens safety
    ({!Diff.weakens}). Witnesses and paths use the encoders of the lint report ({!Ears.Report}). *)

val draft_migration : old_file:string -> new_file:string -> Ears.Ast.spec -> Ears.Ast.spec -> string
(** Draft a starter [.migrate] file from [old_spec] to [new_spec]: implicit identity states as
    comments, a clause stub per removed state, a [drop] per removed or retyped field, and a [set]
    stub per new scalar field. *)

(** {1 Fragments, for documents that report the same changes} *)

val rule_text : Ears.Ast.rule -> string
(** A rule on one line, close to how it is written, without its ID. *)

val effect_line : Diff.effect_change -> string
(** A change to a matched rule's effect, as a line: ["target: `stay` → `transition to Done`"]. *)

val handling_text : Diff.handling -> string option -> string
(** How an event was handled in a state, with the rule that handled it: ["reject (R-1)"]. *)
