module Ts = Smt.Transition_system

val find_redundancies : Z3_env.env -> Ears.Finding.finding list
val check_initial : Z3_env.env -> Ears.Finding.finding list
