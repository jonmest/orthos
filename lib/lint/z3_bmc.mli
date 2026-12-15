module Ts = Smt.Transition_system

val path_witness :
  Z3_env.env ->
  Ears.Finding.counterexample ->
  string list ->
  (string * Ears.Finding.value) list option

val seconds : int -> string

val bounded :
  Z3_env.env ->
  Smt.Triage.candidate list ->
  Vacuity.candidate list ->
  Ears.Finding.finding list * int * Vacuity.candidate list
