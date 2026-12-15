(** The commands a core emits, and the record of handlers a shell supplies to run them. *)

open Model.Ir

val command_type : model:model -> Layout.t
(** [type command], a constructor per command. *)

val handlers_type : model:model -> Layout.t
(** [type 'r command_handlers], a required function per command. *)

val commands : model:model -> Layout.t
(** [command], [command_name], the handlers and [run_command]; a placeholder command for a spec that
    declares none. *)
