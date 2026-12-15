module Ts = Smt.Transition_system

type safety =
  | Invariant of string
  | Forbid of { id : string; state : string; commands : string list }

val default_bmc_budget_ms : int
val default_proof_budget_ms : int

val unbounded :
  Z3_env.env ->
  timeout_ms:int ->
  budget_ms:int ->
  proved_invariants:string list ->
  Ears.Finding.finding list ->
  Ears.Finding.evidence list ->
  Ears.Finding.finding list * Ears.Finding.evidence list

val unreachable_states : Ears.Finding.finding list -> string list

val explain :
  Z3_env.env ->
  proved_invariants:string list ->
  timeout_ms:int ->
  Smt.Chc.bad ->
  Smt.Chc.certificate ->
  string option
