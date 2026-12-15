open Ears.Ast
module D = Diff
module F = Ears.Finding

type t = {
  spec : string;  (** the spec file's name, without its directory *)
  rules : (string * string) list;  (** locked ID and its text, in rule order *)
  snapshot : string;  (** the whole spec as it was when the rules were locked *)
}

let version = 1
let spec t = t.spec
let locked t = List.map fst t.rules
let snapshot t = t.snapshot
let default_path spec_file = Filename.remove_extension spec_file ^ ".lock.json"

let safety_ids (spec : spec) =
  List.filter_map (fun (r : rule) -> if is_safety_rule r then Some r.id else None) spec.rules

let find_rule (spec : spec) id = List.find_opt (fun (r : rule) -> r.id = id) spec.rules

(* --- The lock file --- *)

let rules_of (spec : spec) ids =
  List.filter_map
    (fun (r : rule) -> if List.mem r.id ids then Some (r.id, Diff_report.rule_text r) else None)
    spec.rules

let create ~spec_file ~source (spec : spec) ids =
  match List.filter (fun id -> find_rule spec id = None) ids with
  | [] -> Ok { spec = Filename.basename spec_file; rules = rules_of spec ids; snapshot = source }
  | unknown -> Error (Printf.sprintf "%s has no rule %s" spec_file (String.concat ", " unknown))

let to_string t =
  Yojson.Safe.pretty_to_string
    (`Assoc
       [
         ("version", `Int version);
         ("spec", `String t.spec);
         ( "locked",
           `List
             (List.map
                (fun (id, text) -> `Assoc [ ("id", `String id); ("text", `String text) ])
                t.rules) );
         ("snapshot", `String t.snapshot);
       ])
  ^ "\n"

let ( let* ) = Result.bind

let of_string content =
  let open Yojson.Safe.Util in
  let* json =
    match Yojson.Safe.from_string content with
    | json -> Ok json
    | exception Yojson.Json_error msg -> Error ("not valid JSON: " ^ msg)
  in
  let* t =
    try
      let v = to_int (member "version" json) in
      if v <> version then
        Error (Printf.sprintf "unsupported lock file version %d (expected %d)" v version)
      else
        Ok
          {
            spec = to_string (member "spec" json);
            snapshot = to_string (member "snapshot" json);
            rules =
              List.map
                (fun r -> (to_string (member "id" r), to_string (member "text" r)))
                (to_list (member "locked" json));
          }
    with Type_error (msg, _) -> Error ("malformed lock file: " ^ msg)
  in
  let* snapshot_spec =
    match Ears.Parse.spec_of_string t.snapshot with
    | Ok s -> Ok s
    | Error e ->
        Error
          (Printf.sprintf "its snapshot of the spec does not parse: %s"
             (Ears.Parse.string_of_error ~file:t.spec e))
  in
  if List.sort compare (rules_of snapshot_spec (locked t)) <> List.sort compare t.rules then
    Error
      "the locked rules do not match its snapshot of the spec (the file was edited by hand; \
       restore it from version control)"
  else Ok (t, snapshot_spec)

(* --- Checking --- *)

type rule_class = Invariant | Forbidden_emission | Temporal_rule | Event_rule

let class_text = function
  | Invariant -> "an invariant"
  | Forbidden_emission -> "a forbidden emission"
  | Temporal_rule -> "a temporal rule"
  | Event_rule -> "a transition rule"

let class_of (r : rule) =
  match r.kind with
  | Ubiquitous _ | StateDriven _ -> Invariant
  | StateForbidEmit _ -> Forbidden_emission
  | Temporal _ -> Temporal_rule
  | EventDriven _ -> Event_rule

let guard_problem (c : D.comparison) =
  let w = F.string_of_witness in
  match c with
  | Same -> None
  | Wider admitted -> Some ("its guard is wider: it now admits " ^ w admitted, Some admitted)
  | Narrower excluded ->
      Some ("its guard is narrower: it no longer admits " ^ w excluded, Some excluded)
  | Different { admitted; excluded } ->
      Some
        ( Printf.sprintf "its guard changed: it now admits %s and no longer admits %s" (w admitted)
            (w excluded),
          Some admitted )

(* What changed in a locked event rule, each with a witness when one shows it *)
let event_problems (d : D.t) id =
  let matched =
    List.find_map
      (function
        | D.Rule_matched m when m.old_rule.id = id -> Some m
        | D.Rule_matched _ | Rule_added _ | Rule_removed _ -> None)
      d.rules
  in
  let changes =
    match matched with
    | None -> []
    | Some m ->
        Option.to_list (Option.bind m.guard guard_problem)
        @ List.map (fun e -> (Diff_report.effect_line e, None)) m.effects
  in
  let cells =
    List.filter_map
      (fun (c : D.cell_change) ->
        if c.before_rule = Some id then
          Some
            ( Printf.sprintf "in %s, event %s: was %s, now %s" c.state c.event
                (Diff_report.handling_text c.before c.before_rule)
                (Diff_report.handling_text c.after c.after_rule),
              Some c.witness )
        else None)
      d.cells
  in
  (* a changed cell is usually the same change seen in the state x event
     table; it is reported alone when another rule now takes inputs this
     one handled *)
  if changes = [] then cells else changes

type safety_problem = Now_weaker of string * F.witness | Now_stronger of string * F.witness

let safety_problems (d : D.t) id =
  List.filter_map
    (fun (c : D.safety_change) ->
      if c.id <> id then None
      else
        match c.verdict with
        | D.Weakened { allowed; witness } ->
            Some
              (Now_weaker
                 ( (match allowed with
                   | Some a -> "it now allows " ^ a
                   | None -> "the new spec allows what it forbade"),
                   witness ))
        | D.Strengthened { forbidden; witness } ->
            Some
              (Now_stronger
                 ( (match forbidden with
                   | Some f -> "it now forbids " ^ f
                   | None -> "it now forbids more"),
                   witness ))
        | D.Restated -> None)
    d.safety

let violation ?witness ?line id message =
  F.make ?witness ?line Error LockedRuleViolation [ id ]
    (Printf.sprintf "locked rule %s %s" id message)

let safety_findings ~line ~old_rule ~new_rule id problems =
  let weaker =
    List.filter_map (function Now_weaker (w, x) -> Some (w, x) | Now_stronger _ -> None) problems
  and stronger =
    List.filter_map (function Now_stronger (w, x) -> Some (w, x) | Now_weaker _ -> None) problems
  in
  match (weaker, stronger) with
  | (_, witness) :: _, _ ->
      [
        violation ~witness ?line id
          (Printf.sprintf "was weakened: %s (was: %s; now: %s)"
             (String.concat "; " (List.map fst weaker))
             (Diff_report.rule_text old_rule) (Diff_report.rule_text new_rule));
      ]
  | [], (what, witness) :: _ ->
      [
        F.make ~witness ?line Note LockedRuleStrengthened [ id ]
          (Printf.sprintf
             "locked rule %s was strengthened: %s (a human can run `orthos lock` to lock the \
              stronger rule)"
             id what);
      ]
  | [], [] -> []

let findings_of_rule ~(old_spec : spec) ~(new_spec : spec) (d : D.t) id =
  match (find_rule old_spec id, find_rule new_spec id) with
  | None, _ -> []
  | Some old_rule, None ->
      [ violation id (Printf.sprintf "was removed (it was: %s)" (Diff_report.rule_text old_rule)) ]
  | Some old_rule, Some new_rule when class_of old_rule <> class_of new_rule ->
      [
        violation ~line:new_rule.line id
          (Printf.sprintf "is now %s, it was %s (now: %s)"
             (class_text (class_of new_rule))
             (class_text (class_of old_rule))
             (Diff_report.rule_text new_rule));
      ]
  | Some old_rule, Some new_rule -> (
      match class_of old_rule with
      | Event_rule -> (
          match event_problems d id with
          | [] -> []
          | problems ->
              [
                violation ?witness:(List.find_map snd problems) ~line:new_rule.line id
                  (Printf.sprintf "changed behaviour: %s (locked as: %s)"
                     (String.concat "; " (List.map fst problems))
                     (Diff_report.rule_text old_rule));
              ])
      | Invariant | Forbidden_emission | Temporal_rule ->
          safety_findings ~line:(Some new_rule.line) ~old_rule ~new_rule id (safety_problems d id))

let findings ~old_spec ~new_spec d ids =
  List.concat_map (findings_of_rule ~old_spec ~new_spec d) ids

let check ?old_imports ?new_imports ~depth ~proof_timeout_ms ~proof_budget_ms (t, old_spec) new_spec
    =
  let d =
    D.compare ?old_imports ?new_imports ~depth ~proof_timeout_ms ~proof_budget_ms old_spec new_spec
  in
  (* a comparison Z3 could not decide is no verdict: the lock is not checked *)
  List.map
    (fun what ->
      F.make Error Unknown []
        (Printf.sprintf "Z3 gave up on %s, so the locked rules could not be fully checked" what))
    d.gave_up
  @ findings ~old_spec ~new_spec d (locked t)

let cross_reference_migration ~locked ~(migration : Migrate.result) (lock_findings : F.finding list)
    : F.finding list =
  let m3_status rule_id =
    let violated =
      List.exists
        (fun (mf : F.finding) ->
          mf.kind = F.MigrationInvariantViolation && List.mem rule_id mf.rule_ids)
        migration.findings
    in
    if violated then Some "M3 migration preservation VIOLATED for in-flight entities"
    else
      let levels =
        List.filter_map
          (fun (e : Migrate.evidence) ->
            match e.subject with
            | Preservation { rule; _ } when rule = rule_id -> Some e.level
            | Totality _ | Preservation _ | Continuation _ -> None)
          migration.evidence
      in
      match levels with
      | [] -> None
      | ls ->
          if List.exists (function F.Violated -> true | Proved _ | Bounded _ -> false) ls then
            Some "M3 migration preservation violated"
          else if List.exists (function F.Bounded _ -> true | Proved _ | Violated -> false) ls
          then Some "M3 migration preservation bounded (not proved)"
          else Some "M3 migration preservation proved"
  in
  let annotated =
    List.map
      (fun (f : F.finding) ->
        match f.rule_ids with
        | id :: _ when f.kind = F.LockedRuleStrengthened -> (
            match m3_status id with
            | Some note -> { f with message = Printf.sprintf "%s (%s)" f.message note }
            | None -> f)
        | _ :: _ | [] -> f)
      lock_findings
  in
  let locked_migration =
    List.filter_map
      (fun (mf : F.finding) ->
        if List.exists (fun id -> List.mem id locked) mf.rule_ids then
          Some { mf with message = Printf.sprintf "[locked rule] %s" mf.message }
        else None)
      migration.findings
  in
  annotated @ locked_migration
