(** Helpers and fixtures shared by the test executables. *)

(** {1 Strings} *)

val contains : string -> string -> bool
(** [contains sub s] holds when [sub] occurs in [s]. *)

val contains_substring : sub:string -> string -> bool
(** [contains] with a labelled substring. *)

val index_of : string -> string -> int
(** The position of the first occurrence of [sub] in [s]; raises [Invalid_argument] when there is
    none. *)

(** {1 Running the orthos command} *)

val orthos : string
(** The path of the built CLI. *)

val read_all : string -> string
(** The contents of a file. *)

val run : string list -> int * string * string
(** The exit status, stdout and stderr of orthos run with the arguments. *)

val temp_file : suffix:string -> string -> string
(** [temp_file ~suffix content] writes [content] to a fresh temporary file and returns its path. *)

val temp_spec : string -> string
(** [temp_file] for spec source, with the [.orthos] suffix. *)

val json_report : string list -> int * Yojson.Safe.t
(** The exit status and parsed report of orthos run with [--format json]. *)

(** {1 JSON reports} *)

module J = Yojson.Safe.Util

val findings_of : Yojson.Safe.t -> Yojson.Safe.t list
val strings : Yojson.Safe.t -> string list
val ints : Yojson.Safe.t -> int list
val finding_of_kind : Yojson.Safe.t -> string -> Yojson.Safe.t

(** {1 Parsing and findings} *)

val parse_string : string -> Ears.Ast.spec
val parse_file : string -> Ears.Ast.spec
val show_findings : Ears.Finding.finding list -> string
val expect_no_errors : Ears.Finding.finding list -> unit
val expect_no_findings : Ears.Finding.finding list -> unit

val the_finding : Ears.Finding.kind -> Ears.Finding.finding list -> Ears.Finding.finding
(** The single finding of the kind; fails when there are none or several. *)

val sorted_ids : Ears.Finding.finding -> string list
val examples_dir : string
val example_specs : unit -> string list

(** {1 Type checking} *)

val typecheck : ?imported_specs:(string * Ears.Ast.spec) list -> string -> Ears.Finding.finding list

val type_errors :
  ?imported_specs:(string * Ears.Ast.spec) list -> string -> Ears.Finding.finding list

val the_type_error : Ears.Finding.kind -> string -> Ears.Finding.finding
val check_message : Ears.Finding.finding -> string -> unit

(** {1 Counterexamples and values} *)

val witness_value : Ears.Finding.finding -> string -> Ears.Finding.value
val value : Ears.Finding.value Alcotest.testable
val itf_of_counterexample : Ears.Finding.counterexample -> string
val the_counterexample : Ears.Finding.finding -> Ears.Finding.counterexample
val outcomes : Ears.Finding.counterexample -> string list
val final_value : Ears.Finding.counterexample -> string -> Ears.Finding.value

(** {1 Spec fixtures} *)

val multi_rule_wizard_src : string
val escrow_spec_src : string
val sub_machine_parent_src : string
val sub_machine_child_src : string
val payment_with_rules : string -> string
val wallet_with_rules : string -> string
val counter_trace : int list -> string
