(** TRACE-02 + RUN-02 + RUN-04: Event-aware conformance checking, batch verification of production
    event exports (JSONL audit logs and ITF trace directories), and real-clock deadline / liveness
    checks. *)

type deadline_spec = {
  state : string option;
      (** [None] applies to all waiting states (states entered by a replies command) *)
  max_wait_ms : int;
}

type violation_kind =
  | Outcome_mismatch
  | Rule_mismatch
  | Target_mismatch
  | Command_mismatch
  | Deadline_exceeded
  | Itf_violation
  | Eval_error
  | Parse_error

type violation = {
  source : string;
  entity_id : string;
  step_index : int;
  kind : violation_kind;
  rule_id : string option;
  message : string;
}

type batch_report = {
  domain : string;
  files_checked : int;
  entities_checked : int;
  events_checked : int;
  violations : violation list;
}

val string_of_violation_kind : violation_kind -> string

val parse_deadline : string -> (deadline_spec, string) result
(** Parse a deadline spec string: either ["<ms>"] (for all waiting states) or ["<State>:<ms>"]. *)

val group_by_entity :
  source:string ->
  string ->
  (string * (int * (string * Yojson.Safe.t) list) list) list * violation list
(** The records of a JSONL log by entity ID, in order of first appearance, each with its line
    number; and a [Parse_error] for each line that is not a JSON object. *)

val verify_jsonl :
  ?deadlines:deadline_spec list ->
  ?now_ms:int ->
  source:string ->
  Ears.Ast.spec ->
  string ->
  batch_report
(** Verify a JSONL stream (one JSON event/audit record per line, grouped by [entity_id]) against
    [spec], checking full event-aware conformance (outcome, rule, target state, commands) and
    optional real-clock deadlines. *)

val verify_batch :
  ?deadlines:deadline_spec list -> ?now_ms:int -> Ears.Ast.spec -> string -> batch_report
(** Verify a file (.jsonl or .itf.json) or every .jsonl/.itf.json file in a directory against
    [spec]. *)

val to_text : batch_report -> string
val to_json : batch_report -> Yojson.Safe.t

val deadline_for : waiting_states:string list -> deadline_spec list -> string -> int option
(** The deadline that applies to a state: its own, else the catch-all one when the state is a
    waiting state. *)
