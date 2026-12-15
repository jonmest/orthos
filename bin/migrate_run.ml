open Load
open Lint_run

(* Resolution errors leave expressions that cannot be lowered; the
   migration's own static findings do not *)
let blocks_solving (f : Ears.Finding.finding) =
  f.severity = Error
  && not
       (List.mem f.kind
          [
            MigrationVersionMismatch;
            MigrationMissingField;
            MigrationUndroppedField;
            MigrationResurrectsTerminal;
          ])

let solve ~depth ~require_proof proof (lm : loaded_migration) =
  if List.exists blocks_solving lm.static then None
  else
    Some
      (Migrate.check ~old_imports:lm.old_imports ~new_imports:lm.new_imports ~depth
         ~proof_timeout_ms:proof.per_rule_ms ~proof_budget_ms:proof.budget_ms ~require_proof lm.plan)

let findings (lm : loaded_migration) (checked : Migrate.result option) =
  lm.static @ match checked with Some c -> c.findings | None -> []

let check_loaded_migration ~depth proof (lm : loaded_migration) =
  let checked = solve ~depth ~require_proof:false proof lm in
  (lm.plan, findings lm checked, checked)
