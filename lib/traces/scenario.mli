(** Spec-level Given/When/Then scenarios (BEH-03) and counterexample-to-scenario emission (FLOW-02).

    Syntax:
    {[
      scenario "name":
        given { status = Created, amount = 100, kyc_verified = true }
        when Fund(deposit_amount = 100)
        then outcome == transitioned and status == Funded and emits PersistState
    ]} *)

type expected_outcome = ExpTransitioned | ExpRejected | ExpIgnored | ExpUnhandled

type assertion =
  | AssertOutcome of expected_outcome
  | AssertRule of string
  | AssertField of string * Trace.value
  | AssertEmits of string list

type step_call = { event : string; params : (string * Trace.value) list }

type scenario = {
  name : string;
  given : (string * Trace.value) list;
  steps : step_call list;
  assertions : assertion list;
}

type outcome = Pass | Fail of string list
type run_result = { scenario : scenario; outcome : outcome }

val parse_string : string -> (scenario list, string) result
val to_string : scenario -> string

val run_one : Ears.Ast.spec -> scenario -> run_result
(** Execute one scenario against [spec] using {!Trace.eval_step}. *)

val run_all : Ears.Ast.spec -> scenario list -> run_result list
(** Execute all scenarios against [spec]. *)

val of_finding : Ears.Finding.finding -> scenario option
(** Convert a lint finding with a counterexample path into a regression scenario (FLOW-02). Returns
    [None] when the finding has no counterexample. *)

val pinning : name:string -> Ears.Finding.counterexample -> scenario option
(** A scenario that replays the path and pins what its last step does: the outcome, the commands
    emitted and every field of the state after it. It fails on a version of the spec that takes that
    step differently, unless only a command's payload differs. [None] for a path with no step. *)

val append_dedup : path:string -> scenario list -> (int, string) result
(** Append [new_scenarios] to [path], skipping any whose [(given, steps)] trace is already covered
    by an existing scenario in [path]. Returns the number of scenarios added. *)
