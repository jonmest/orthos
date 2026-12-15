(** MINE-01: Spec mining MVP. Infers a clean, parseable, type-correct draft [.orthos] specification
    from production JSONL event/audit logs. *)

val mine_jsonl : domain:string -> string -> (string, string) result
(** [mine_jsonl ~domain content] synthesizes a draft [.orthos] spec string from a JSONL stream of
    transition records ([entity_id], [from], [event], [to], [commands], [params], [outcome]). *)
