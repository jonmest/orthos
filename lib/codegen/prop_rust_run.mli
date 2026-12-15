(** The property-test runner: the command boundary oracle and the loop over seeded random steps. *)

val command_boundary : Model.Ir.model -> Layout.t
(** [check_command_boundary], which reports the [forbid ... emits] rules a step's commands break. *)

val property_runner : core_crate:string -> Model.Ir.model -> Layout.t
(** [run_core_property_tests]: for every seed, random events whose step is deterministic, whose
    commands respect the boundary, whose result restores, and whose non-transitions leave the state
    unchanged. *)
