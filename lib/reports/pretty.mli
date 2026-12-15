(** Spec fragments as text, shared by the documents generated from a spec ([doc], [viz], [review]).
    Expressions print with {!Ears.Ast.string_of_expr}, the one printer of spec syntax. *)

val pretty_ty : Ears.Ast.ty -> string

val pretty_cmd : Ears.Ast.command_emit -> string
(** A command with its argument expressions: ["Name(arg, ...)"]. *)

val table_text : string -> string
(** Free text in a Markdown table cell: a [|] would end the cell. *)
