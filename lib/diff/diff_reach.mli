val evidence_changes :
  before:Ears.Finding.evidence list option ->
  after:Ears.Finding.evidence list option ->
  Diff_types.evidence_change list

val reachability : Diff_query.env -> depth:int -> Diff_types.reachability_change list

val unmapped_states :
  Diff_query.env ->
  depth:int ->
  proof_timeout_ms:int ->
  proof_budget_ms:int ->
  Ears.Finding.finding list
