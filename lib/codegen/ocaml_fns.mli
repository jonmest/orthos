(** The pure functions of a spec: calculations the shell implements, which the core takes as a
    first-class module and checks against their contracts at every call. *)

open Model.Ir

val context_param : model:model -> reads:bool -> calls:bool -> string
(** The parameters of a function that reads the configuration or calls the pure functions, each
    named with a leading underscore where the body does not use it. *)

val context_arg : model -> string
(** The matching arguments. *)

val contracted : calls:bool -> broken:string -> Layout.t -> Layout.t
(** The body of a function, nested one level: [body] evaluates an expression. When [calls] it is
    guarded with [try], giving [broken] when a call breaks a contract; the [Contract_breach]
    variable is [violation]. *)

val types : model:model -> Layout.t
(** The [FUNCTIONS] module type, the argument modules and the contract violation, for the core. *)

val interface : model:model -> Layout.t
(** The same for the [.mli], with the check functions. *)

val implementation : model:model -> Layout.t
(** The contract checks, the checked wrappers of the functions the core calls, and the sample
    arguments. *)
