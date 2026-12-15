module Ts = Smt.Transition_system

val check_overlaps : Z3_env.env -> string * Z3_env.event_rule list -> Smt.Triage.candidate list
val check_gaps : Z3_env.env -> string * Z3_env.event_rule list -> Smt.Triage.candidate list
