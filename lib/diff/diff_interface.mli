val command_text : Ears.Ast.spec -> Ears.Ast.signature -> string
val event_text : Ears.Ast.spec -> Ears.Ast.signature -> string
val fn_signature_text : Ears.Ast.fn_decl -> string
val interface : Ears.Ast.spec -> Ears.Ast.spec -> Diff_types.interface_change list
val ranges : Ears.Ast.spec -> Ears.Ast.spec -> Diff_types.range_change list
val slot_name : Diff_types.slot -> string
val loosened : Diff_types.t -> string list
