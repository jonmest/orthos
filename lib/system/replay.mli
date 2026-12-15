(** Replaying a trace of a system ([orthos verify file.system --trace t.json]): every member the
    trace records is an instance of its own, and every step is the system's rules over them, as the
    generated system [step] runs them. A step whose recorded state is not the one the rules give is
    [trace-illegal-transition]; one that leaves unchanged a member that the fired rule's
    [step every] changes is [trace-torn-broadcast]. Every state is checked against the invariants,
    of one member and of two, and every member's parent link; the first state must be initial, with
    no members. *)

type summary = { states : int; steps : int; members : int  (** the members the trace names *) }

val verify :
  system_file:string ->
  trace_file:string ->
  Check.checked ->
  string ->
  (summary, Ears.Report.located list) result
(** The trace in this text ({!Replay_trace}), or every finding about it. *)
