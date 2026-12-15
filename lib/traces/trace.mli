(** Replay of an ITF JSON execution trace against a spec ([orthos verify]).

    Every state is checked against the declared states and the invariants, every emission against
    the forbidden-emission rules, and every step that changes something against the transition
    rules. A state's ["calls"] lists the pure-function calls that led to it, each with ["fn"],
    ["args"] and ["result"]: every one is checked against its function's contract, and the spec's
    calls are evaluated with them. All violations are reported, not just the first. *)

(** A field value decoded from the trace. Sub-machine values are abstracted to their status
    ([VState]). *)
type value = Trace_types.value =
  | VInt of int
  | VBool of bool
  | VString of string
  | VState of string
  | VEnum of string  (** an enum value, without the enum's name *)
  | VSet of value list
  | VMap of (value * value) list

val canonical : value -> value
(** Canonical form: sets and maps sorted recursively, so structural equality is semantic. *)

val equal_value : value -> value -> bool
val string_of_value : value -> string

val value_of_finding : Ears.Finding.value -> value
(** A value of a finding's witness or path, as a trace value. *)

(** Why a rule could not be evaluated over a trace state. *)
type eval_error = Trace_types.eval_error =
  | IntOverflow of { expr : Ears.Ast.expr; left : int; right : int }
      (** spec Ints are unbounded, replay is exact only within 63 bits *)
  | MissingKey of { expr : Ears.Ast.expr; key : value }
      (** the spec indexes a map at a key the trace's map does not hold *)
  | MissingCall of { expr : Ears.Ast.expr; args : value list }
      (** the spec calls a pure function with arguments the trace records no call for *)

val string_of_eval_error : eval_error -> string

type emitted_command = { cmd_name : string; cmd_args : value list }
(** A command emitted by a concrete step, with its evaluated arguments. *)

(** The result of evaluating one concrete step of a spec. *)
type step_result =
  | StepTransitioned of {
      rule : string;
      state : (string * value) list;
      commands : emitted_command list;
    }
  | StepRejected of { rule : string; reason : string; state : (string * value) list }
  | StepIgnored of { rule : string; reason : string; state : (string * value) list }
  | StepUnhandled of { state : (string * value) list }

type call = { fn : string; args : value list; result : value }
(** A call of a pure function, with the values of its arguments and its result. *)

val eval_step :
  ?calls:call list ->
  Ears.Ast.spec ->
  state:(string * value) list ->
  event:string ->
  params:(string * value) list ->
  (step_result, eval_error) result
(** Evaluate a single concrete step [(state, event, params)] under the spec's first-match semantics.
    A call of a pure function returns the result [calls] records for its arguments ([MissingCall]
    when there is none). Updates and command arguments are evaluated simultaneously in the
    pre-state, with [params] shadowing fields of the same name. The spec must type-check. *)

(** States are identified by their ITF index. *)
type violation =
  | UnknownState of { state_index : int; state_name : string }
  | NotInitial of { state_index : int; reason : string }
      (** the first state does not satisfy the initial declaration *)
  | InvariantViolation of { state_index : int; rule_id : string }
  | ForbiddenEmission of {
      state_index : int;
      rule_id : string;
      state_name : string;
      command : string;
    }
  | IllegalTransition of {
      from_index : int;
      to_index : int;
      from_state : string;
      to_state : string;
      emitted : string list;
    }
  | IllegalMigration of {
      from_index : int;
      to_index : int;
      from_state : string;
      to_state : string;
      reason : string;
    }
  | EvalError of { state_index : int; rule_id : string; error : eval_error }
      (** for a step, [state_index] is its source state; the step is then not judged legal or
          illegal *)
  | ContractViolation of { state_index : int; call : call; broken : broken }
      (** a call the trace records in the state (its [calls]) breaks its function's contract *)
  | ParseError of string  (** the trace is unusable; nothing was checked *)

(** What a recorded call breaks: a requires clause (the generated core makes no such call), an
    ensures clause, or purity: the trace records another result for the same arguments. *)
and broken = Requires of Ears.Ast.expr | Ensures of Ears.Ast.expr | Impure of value

type verify_summary = { states_checked : int; transitions_checked : int }

val verify_trace : Ears.Ast.spec -> string -> (verify_summary, violation list) result
(** The spec must type-check: replay relies on every name resolving and every expression being
    well-typed, and raises [Invalid_argument] otherwise. *)

val verify_migration_trace :
  Ears.Migration_plan.t -> string -> (verify_summary, violation list) result
(** Replay an ITF JSON trace that spans a migration: prefix states carrying [#meta.version] of
    [old_spec] are checked against [old_spec], the version change is checked against the migration
    clauses and host [ensures] contracts, and suffix states carrying [#meta.version] of [new_spec]
    are checked against [new_spec]. *)

val string_of_violation : violation -> string
(** ["State #i: ..."] or ["Transition #i -> #j ...: ..."] *)

val located_of_violation :
  spec_file:string -> trace_file:string -> Ears.Ast.spec -> violation -> Ears.Report.located
(** The violation as a finding. Findings about a rule point at the rule in [spec_file]; the others
    point at [trace_file]. *)
