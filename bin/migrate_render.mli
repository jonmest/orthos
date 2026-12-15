(** How a checked migration is shown: text lines and the JSON document. *)

val clause_text : Ears.Migration_plan.clause -> string
val migration_evidence_text : Migrate.evidence -> string

val migration_json :
  Ears.Migration_plan.t ->
  from_file:string ->
  to_file:string ->
  Migrate.result option ->
  Yojson.Safe.t
