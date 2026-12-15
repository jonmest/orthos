open Ears.Ast
module F = Ears.Finding

let critical_ids (spec : spec) =
  List.filter_map (fun (r : rule) -> if r.critical then Some r.id else None) spec.rules

let level_of evidence id =
  List.find_map
    (fun (e : F.evidence) ->
      match e.subject with
      | Rule rid when rid = id -> Some e.level
      | Rule _ | Obligation _ | Correlation _ -> None)
    evidence

let unproved (rule : rule) what =
  F.make ~line:rule.line Error CriticalUnproved [ rule.id ]
    (Printf.sprintf
       "%s is @critical but %s, not proved for every reachable state: a critical rule needs a \
        proof (state the invariant the proof is missing, or raise --proof-timeout and \
        --proof-budget)"
       rule.id what)

let check (spec : spec) evidence =
  List.concat_map
    (fun (rule : rule) ->
      if not rule.critical then []
      else
        match level_of evidence rule.id with
        | Some (Bounded 0) -> [ unproved rule "was only checked one step from valid states" ]
        | Some (Bounded k) ->
            [ unproved rule (Printf.sprintf "was only model-checked to depth %d" k) ]
        | None -> [ unproved rule "has no evidence from lint" ]
        | Some Violated -> []
        | Some (Proved _) -> (
            match contracts_assumed spec rule with
            | [] -> []
            | fns ->
                [
                  F.make ~line:rule.line Warning CriticalAssumesContract [ rule.id ]
                    (Printf.sprintf
                       "%s is @critical and proved, but only assuming %s: the host implements %s, \
                        so the proof holds only for implementations that meet %s"
                       rule.id (contracts_phrase fns)
                       (match fns with [ _ ] -> "it" | _ -> "them")
                       (match fns with [ _ ] -> "it" | _ -> "them"));
                ]))
    spec.rules
