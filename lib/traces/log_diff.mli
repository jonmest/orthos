(** FIND-04: a production log against the written spec ([orthos mine --against]).

    Two lists. What production did that the spec forbids: a recorded outcome, rule, target state or
    command list the spec's replay of the same events does not produce, and recorded field values
    that break an invariant; each a bug or a wrong spec, with its count and entity IDs. And what the
    spec allows that the log never exercised: rules that never fired, states never entered, commands
    never emitted, events never received; each a question (should it be forbidden?).

    The log format is [orthos verify --batch]'s (RUN-02): one JSON record per line, grouped by
    [entity_id], replayed from the entity's first record. *)

type forbidden = {
  kind : string;  (** a {!Batch_verify.violation_kind}, or [invariant] for recorded values *)
  rule_id : string option;
  message : string;
  count : int;
  entities : string list;  (** the first few entity IDs that show it *)
}

type fired = {
  rule : Ears.Ast.rule;
  description : string;  (** the event and what the rule does, e.g. [on Pay: transition to Paid] *)
  times : int;
}

type t = {
  domain : string;
  entities : int;
  events : int;
  forbidden : forbidden list;  (** most frequent first *)
  rules : fired list;  (** every event rule, in spec order, with how often the replay fired it *)
  states_unseen : string list;
  commands_unseen : string list;
  events_unseen : string list;
}

val compare : source:string -> Ears.Ast.spec -> string -> t
(** [compare ~source spec content] reads the JSONL [content] against [spec]. *)

val visited : source:string -> Ears.Ast.spec -> string -> (string * Trace.value) list list
(** Every state the log's entities went through, in order: each entity's initial state, then after
    each event the spec's replay with the status and field values the record shows over it. For
    guarantee candidates seen in production ([orthos harden --only questions --log], FIND-03). *)

val never_fired : t -> fired list
(** The rules the log never exercised. *)

val to_text : t -> string
val to_json : t -> Yojson.Safe.t
