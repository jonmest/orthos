(** The names of the types and functions a generated core declares. *)

val state_type : Model.Ir.model -> string
(** [<Domain>State] *)

val event_type : Model.Ir.model -> string
val command_type : Model.Ir.model -> string
val handlers_type : Model.Ir.model -> string
val result_type : Model.Ir.model -> string
val audit_type : Model.Ir.model -> string
val parse_event_result_type : Model.Ir.model -> string

val model_status_type : Model.Ir.model -> string
(** [<Domain>Status], the status of the core's own state. *)

val config_type : Model.Ir.model -> string
val functions_type : Model.Ir.model -> string
val args_type : Ears.Ast.fn_decl -> string
val violation_name : Ears.Ast.fn_decl -> string
val check_name : Ears.Ast.fn_decl -> string
val samples_name : Ears.Ast.fn_decl -> string
val checked_name : Ears.Ast.fn_decl -> string

val context_params : Model.Ir.model -> (string * string) list
(** The last parameters, with their types, of the functions that read the configuration or call the
    pure functions: [config] of [<Domain>Config], then [fns] of [<Domain>Functions]. *)

val context_param : ?name:(string -> string) -> Model.Ir.model -> string
(** {!context_params} as written after other parameters, [", config: <Domain>Config"]; [""] for
    none. [name] renames them (see {!Ts_identifiers.parameter}). *)

val context_arg : Model.Ir.model -> string
(** The matching arguments. *)
