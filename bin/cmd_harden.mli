(** Commands that probe how well a spec is pinned down: scenarios, mutation testing, simplification
    and the combined hardening report. *)

val run_test : Report.format -> string -> string -> int
(** [orthos test]: format, spec, scenario file. *)

val run_mutate : Report.format -> int -> int -> bool -> string option -> bool -> string -> int
(** [orthos harden --only mutants]: format, depth, maximum mutants, [--strict], [--scenarios],
    [--capture], spec. *)

val run_simplify : Report.format -> bool -> bool -> string -> int
(** [orthos harden --only simplify]: format, [--apply-safe], [--bump], spec. *)

val run_harden : Report.format -> int -> int -> string option -> string -> int
(** [orthos harden]: format, depth, maximum mutants, [--scenarios], spec. *)
