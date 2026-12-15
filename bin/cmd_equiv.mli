(** Commands relating two specs: equivalence, refinement, policy packs. *)

val run_equiv : Report.format -> string option -> string -> string -> int
(** [orthos diff --require equivalent]: format, [--map], old spec, new spec. Status 1 when the specs
    are not equivalent, 2 when a file cannot be loaded. *)

val run_refine : Report.format -> bool -> string -> string -> int
(** [orthos diff --require refines]: format, [--no-stutter], old spec, new spec. *)

val run_policy_check : Report.format -> string -> string -> int
(** [orthos policy check]: format, policy, spec. *)
