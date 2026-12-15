(** Pure functions: the shell implements them, the core checks their contracts at every call. *)

val types : mode:Ts_syntax.mode -> model:Model.Ir.model -> Layout.t
(** The [<Domain>Functions] interface, the argument records and [ContractViolation]. *)

val functions : mode:Ts_syntax.mode -> model:Model.Ir.model -> Layout.t
(** The contract-breach runtime, and for every function its violation check, checked wrapper,
    samples and contract check. *)

val contracted : calls:bool -> result_type:string -> broken:string -> Layout.t -> Layout.t
(** [contracted ~calls ~result_type ~broken body] is [body], run by [withContracts] when [calls]
    says it calls a pure function. [broken] is the function of the violation that gives the result
    when a call breaks its contract. *)
