(* Pure structured audit record with OpenTelemetry-friendly fields *)
module Audit_record = struct
  type t = {
    domain : string;
    version : int;
    entity_id : string;
    event : string;
    outcome : string;
    rule_id : string option;
    reason : string option;
    from_state : string;
    to_state : string;
    commands : string list;
  }
end

type audit_record = Audit_record.t

(* OpenTelemetry-compatible attribute pairs *)
let audit_otel_attributes (r : audit_record) : (string * string) list =
  [
    ("orthos.domain", r.Audit_record.domain);
    ("orthos.version", string_of_int r.Audit_record.version);
    ("orthos.entity_id", r.Audit_record.entity_id);
    ("orthos.event", r.Audit_record.event);
    ("orthos.outcome", r.Audit_record.outcome);
    ("orthos.from_state", r.Audit_record.from_state);
    ("orthos.to_state", r.Audit_record.to_state);
    ("orthos.commands", String.concat "," r.Audit_record.commands);
  ]
  @ (match r.Audit_record.rule_id with Some id -> [ ("orthos.rule_id", id) ] | None -> [])
  @ match r.Audit_record.reason with Some msg -> [ ("orthos.reason", msg) ] | None -> []
