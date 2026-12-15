module Ts = Smt.Transition_system

val forbid_rules : Ears.Ast.spec -> (string * string * string list) list
val check_rule : Z3_env.env -> Z3_env.event_rule -> Smt.Triage.candidate list
