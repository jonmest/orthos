(** A spec's configuration values: fixed when the system is deployed, checked by [configure], and
    never persisted. [create], [restore] and [step] borrow the checked configuration as their last
    argument. *)

val config_struct : Model.Ir.model -> string

val config_param : model:Model.Ir.model -> reads:bool -> string
(** The extra parameter of a function that takes the configuration, named [_config] where the body
    does not read it; nothing for a spec without configuration. *)

val config_arg : Model.Ir.model -> string
(** The matching argument, for a call. *)

val layout : Model.Ir.model -> Layout.t
(** The configuration structs, accessors, and [configure]. *)
