(** RUN-03: Out-of-band shadow streaming monitor. Consumes a JSONL stream line-by-line, maintains
    per-entity shadow state via {!Trace.eval_step}, and emits real-time alerts with rule ID and
    entity trace whenever observed outcomes, rules, states, commands, or deadlines diverge from the
    spec. *)

type alert = {
  entity_id : string;
  step_index : int;
  kind : Batch_verify.violation_kind;
  rule_id : string option;
  message : string;
  recent_events : string list;
}

type summary = {
  domain : string;
  entities_tracked : int;
  events_processed : int;
  alerts_emitted : int;
}

type t

val create : ?deadlines:Batch_verify.deadline_spec list -> ?trace_window:int -> Ears.Ast.spec -> t

val process_line : t -> string -> alert list
(** Process one JSONL line, returning any alerts triggered by this event. *)

val run_channel : t -> in_channel -> on_alert:(alert -> unit) -> summary
(** Stream all lines from [ic], invoking [on_alert] immediately on each alert. *)

val summary : t -> summary
val alert_to_text : alert -> string
val alert_to_json : alert -> Yojson.Safe.t
val summary_to_json : summary -> Yojson.Safe.t
