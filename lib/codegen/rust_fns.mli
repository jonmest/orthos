(** A spec's pure functions: calculations the shell implements. The core takes them as a
    [&dyn <Domain>Functions], checks the contract of every call, and reports the first violation
    instead of the result. *)

val functions_trait : Model.Ir.model -> string

val fns_param : model:Model.Ir.model -> calls:bool -> string
(** The extra parameter of a function that takes the pure functions, named [_fns] where the body
    does not call them; nothing for a spec without any. *)

val context_param : model:Model.Ir.model -> reads:bool -> calls:bool -> string
(** The extra parameters of a function that reads the configuration or calls the pure functions. *)

val context_arg : Model.Ir.model -> string
(** The matching arguments, for a call. *)

val layout : Model.Ir.model -> Layout.t
(** The trait, the contract types, the contract checks and the [Checked] wrapper. *)
