(** The interactive state diagram of a spec ([orthos doc --as diagram]). *)

val generate_html : Ears.Ast.spec -> string
(** A self-contained HTML page with the lifecycle as a pannable, filterable diagram. *)
