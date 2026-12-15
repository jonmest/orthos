val lost_guarantees :
  old_imports:(string * Ears.Ast.spec) list ->
  new_imports:(string * Ears.Ast.spec) list ->
  depth:int ->
  proof_timeout_ms:int ->
  proof_budget_ms:int ->
  Ears.Ast.spec ->
  Ears.Ast.spec ->
  Ears.Finding.finding list
