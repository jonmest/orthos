(** The stakeholder document of a spec ([orthos doc]). *)

val generate_markdown : Ears.Ast.spec -> string
(** Markdown with the lifecycle diagram, data model, rules and the state x event table. *)

val state_diagram : Ears.Ast.spec -> string
(** The lifecycle as the body of a Mermaid [stateDiagram-v2] block. *)
