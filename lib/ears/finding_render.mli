open Finding_types

type field_change = { field : string; before : value option; after : value option }
(** What one step did to one field. A state-scoped field has no value outside its states:
    [before = None] when the step enters such a state, [after = None] when it leaves it. *)

val string_of_witness : witness -> string
(** A witness as ["name = value, ..."]. *)

val string_of_emitted : emitted -> string
(** A command with its payload values in declared order: ["Name(v1, v2)"]. *)

val string_of_call : call -> string
(** ["refund(100, 3, 30) = 90"]. *)

val string_of_value : value -> string
(** [Int], [Bool] and [State] print bare, [String] quoted, collections in braces. *)

val string_of_step_outcome : step_outcome -> string

val status_first : witness -> witness
(** The same witness with the status (if any) moved first. *)

val string_of_event : step -> string
(** A step's event with its params: ["Pay(amount = 5)"], or the bare name. *)

val field_changes : before:witness -> after:witness -> field_change list
(** The fields whose value differs between two consecutive states, the status first, then the fields
    of [after] in their order, then the fields [after] no longer holds. Unchanged fields are left
    out. *)

val string_of_field_change : field_change -> string
(** ["attempts: 0 -> 1"]; a missing side reads ["(absent)"]. *)

val format_finding : ?file:string -> finding -> string
(** ["file:line: error[kind] ids: message"], followed by the witness on its own line, then the
    counterexample and the other order (if any) one step per line; the location prefix is omitted
    when the finding has no line. *)

val format_counterexample : counterexample -> string
(** A path as {!format_finding} shows it, indented by two spaces, as a delta trace: a header line,
    the configuration, the initial state in full (step 0, the status first), then per step a line
    with the event and the rule that handled it, followed by the pure-function calls, the fields it
    changed ({!string_of_field_change}, or ["(no state change)"]) and the commands it emitted. *)
