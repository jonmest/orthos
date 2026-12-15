module Ts = Smt.Transition_system

val invariant_ids : Z3_env.env -> string list
val flagged : Z3_env.env -> Smt.Triage.candidate list -> string list * string list
val largest_inductive : Z3_env.env -> Z3_env.event_rule list -> string list -> string list

val inductive_invariants :
  Z3_env.env -> Z3_env.event_rule list -> flagged:string list -> string list

val evidence :
  Z3_env.env ->
  Smt.Triage.candidate list ->
  Ears.Finding.finding list ->
  proved_invariants:string list ->
  searched:int ->
  Ears.Finding.evidence list
