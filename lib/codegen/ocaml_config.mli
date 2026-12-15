(** The configuration of a core: values fixed when the system is deployed. *)

open Model.Ir

val param : model:model -> reads:bool -> string
(** The parameter of a function that takes the configuration, named [_config] where the body does
    not read it; nothing for a spec without one. *)

val arg : model -> string
(** The matching argument. *)

val configure : model:model -> Layout.t
(** The [config] type and [configure], which checks every [where]. *)
