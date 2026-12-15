module Ts = Smt.Transition_system

val restore_gaps :
  Z3_env.env ->
  Smt.Triage.candidate list ->
  findings:Ears.Finding.finding list ->
  evidence:Ears.Finding.evidence list ->
  searched:int ->
  Ears.Finding.finding list
