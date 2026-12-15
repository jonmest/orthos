(** The helper functions generated TypeScript defines for itself: [unwrapChecked], [intDiv],
    [intMod], [deepEqual] and [hasKey]. *)

val called_by : mode:Ts_syntax.mode -> Layout.t -> Layout.t
(** The definitions of the helpers the code calls, for the module that holds it. They are not part
    of a core's API, so each module defines its own. *)
