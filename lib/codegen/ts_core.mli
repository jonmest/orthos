(** The pure core: everything that runs, as opposed to the types and the codec. *)

val section : mode:Ts_syntax.mode -> model:Model.Ir.model -> Layout.t
(** The core, without the {!Ts_helpers} it calls. *)

val narrowing : model:Model.Ir.model -> Layout.t -> Layout.t
(** The definitions of [makeState] and [isState] that the code calls: the core's own, and those of a
    module that evaluates its expressions elsewhere. *)
