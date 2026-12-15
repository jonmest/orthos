open Ears.Ast
open Event_decode

type deadline_spec = { state : string option; max_wait_ms : int }

type violation_kind =
  | Outcome_mismatch
  | Rule_mismatch
  | Target_mismatch
  | Command_mismatch
  | Deadline_exceeded
  | Itf_violation
  | Eval_error
  | Parse_error

type violation = {
  source : string;
  entity_id : string;
  step_index : int;
  kind : violation_kind;
  rule_id : string option;
  message : string;
}

type batch_report = {
  domain : string;
  files_checked : int;
  entities_checked : int;
  events_checked : int;
  violations : violation list;
}

let string_of_violation_kind = function
  | Outcome_mismatch -> "outcome-mismatch"
  | Rule_mismatch -> "rule-mismatch"
  | Target_mismatch -> "target-mismatch"
  | Command_mismatch -> "command-mismatch"
  | Deadline_exceeded -> "deadline-exceeded"
  | Itf_violation -> "itf-violation"
  | Eval_error -> "eval-error"
  | Parse_error -> "parse-error"

let parse_deadline s =
  match String.split_on_char ':' s with
  | [ ms_str ] -> (
      match int_of_string_opt (String.trim ms_str) with
      | Some n when n >= 0 -> Ok { state = None; max_wait_ms = n }
      | _ -> Error (Printf.sprintf "invalid deadline %S: expected <ms> or <State>:<ms>" s))
  | [ st; ms_str ] -> (
      match int_of_string_opt (String.trim ms_str) with
      | Some n when n >= 0 -> Ok { state = Some (String.trim st); max_wait_ms = n }
      | _ -> Error (Printf.sprintf "invalid deadline %S: expected <ms> or <State>:<ms>" s))
  | _ -> Error (Printf.sprintf "invalid deadline %S: expected <ms> or <State>:<ms>" s)

let deadline_for ~waiting_states (deadlines : deadline_spec list) (st : string) : int option =
  match List.find_opt (fun d -> d.state = Some st) deadlines with
  | Some d -> Some d.max_wait_ms
  | None ->
      if List.mem st waiting_states then
        match List.find_opt (fun d -> d.state = None) deadlines with
        | Some d -> Some d.max_wait_ms
        | None -> None
      else None

let violation ~source ~eid ~step ?rule_id kind message =
  { source; entity_id = eid; step_index = step; kind; rule_id; message }

(* The lines of a log by entity, in order of first appearance, and the lines that are not events *)
let group_by_entity ~source content =
  let by_entity = Hashtbl.create 16 in
  let entity_order = ref [] in
  let malformed = ref [] in
  List.iteri
    (fun idx raw_line ->
      let line = String.trim raw_line in
      if line <> "" then
        match Yojson.Safe.from_string line with
        | exception Yojson.Json_error msg ->
            malformed :=
              violation ~source ~eid:"?" ~step:(idx + 1) Parse_error
                (Printf.sprintf "line %d: invalid JSON: %s" (idx + 1) msg)
              :: !malformed
        | `Assoc obj ->
            let eid =
              Option.value
                (string_field [ "entity_id"; "orthos.entity"; "id" ] obj)
                ~default:"default"
            in
            if not (Hashtbl.mem by_entity eid) then (
              Hashtbl.add by_entity eid [];
              entity_order := eid :: !entity_order);
            let prev = Hashtbl.find by_entity eid in
            Hashtbl.replace by_entity eid ((idx + 1, obj) :: prev)
        | _ ->
            malformed :=
              violation ~source ~eid:"?" ~step:(idx + 1) Parse_error
                (Printf.sprintf "line %d: expected JSON object" (idx + 1))
              :: !malformed)
    (String.split_on_char '\n' content);
  let entities =
    List.rev_map (fun eid -> (eid, List.rev (Hashtbl.find by_entity eid))) !entity_order
  in
  (entities, List.rev !malformed)

(* TRACE-02: the recorded outcome, rule, target state and commands against what the spec did *)
let mismatches ~source ~eid ~step_idx obj ~ev_name ~outcome ~rule ~next_status ~commands =
  let mismatch kind message =
    Some (violation ~source ~eid ~step:step_idx ?rule_id:rule kind message)
  in
  List.filter_map Fun.id
    [
      (match string_field [ "outcome"; "orthos.outcome" ] obj with
      | Some exp when String.lowercase_ascii exp <> outcome ->
          mismatch Outcome_mismatch
            (Printf.sprintf "event %s: recorded outcome %S, spec produced %S" ev_name exp outcome)
      | Some _ | None -> None);
      (match string_field [ "rule"; "orthos.rule_id" ] obj with
      | Some exp when Some exp <> rule ->
          mismatch Rule_mismatch
            (Printf.sprintf "event %s: recorded rule %S, spec fired %s" ev_name exp
               (Option.value rule ~default:"none"))
      | Some _ | None -> None);
      (match string_field [ "to"; "orthos.to" ] obj with
      | Some exp when exp <> next_status ->
          mismatch Target_mismatch
            (Printf.sprintf "event %s: recorded target state %S, spec reached %S" ev_name exp
               next_status)
      | Some _ | None -> None);
      (match string_list_field [ "commands"; "orthos.commands" ] obj with
      | Some exp when exp <> commands ->
          mismatch Command_mismatch
            (Printf.sprintf "event %s: recorded commands [%s], spec emitted [%s]" ev_name
               (String.concat ", " exp) (String.concat ", " commands))
      | Some _ | None -> None);
    ]

(* One event of an entity: its violations, and the entity's state and the time it entered its
   status afterwards *)
let check_event ~source ~spec ~waiting_states ~deadlines ~eid (cur_state, entered_ts)
    (step_idx, (line_no, obj)) =
  let ts_opt = int_field [ "timestamp_ms"; "ts" ] obj in
  (* RUN-04: check elapsed time in current state before processing this event *)
  let deadline =
    match (entered_ts, ts_opt) with
    | Some t0, Some t1 when t1 > t0 -> (
        let cur_st = status_of_state cur_state in
        match deadline_for ~waiting_states deadlines cur_st with
        | Some limit when t1 - t0 > limit ->
            [
              violation ~source ~eid ~step:step_idx Deadline_exceeded
                (Printf.sprintf "entity %s stayed in %s for %dms (limit %dms) before line %d" eid
                   cur_st (t1 - t0) limit line_no);
            ]
        | Some _ | None -> [])
    | Some _, Some _ | Some _, None | None, _ -> []
  in
  match string_field [ "event"; "orthos.event" ] obj with
  | None ->
      ( deadline
        @ [
            violation ~source ~eid ~step:step_idx Parse_error
              (Printf.sprintf "line %d: missing `event` field" line_no);
          ],
        (cur_state, entered_ts) )
  | Some ev_name -> (
      let params = Event_decode.params spec ev_name obj in
      match Trace.eval_step spec ~state:cur_state ~event:ev_name ~params with
      | Error err ->
          ( deadline
            @ [ violation ~source ~eid ~step:step_idx Eval_error (Trace.string_of_eval_error err) ],
            (cur_state, entered_ts) )
      | Ok res ->
          let outcome, rule, state, commands =
            match res with
            | Trace.StepTransitioned { rule; state; commands } ->
                ( "transitioned",
                  Some rule,
                  state,
                  List.map (fun (c : Trace.emitted_command) -> c.cmd_name) commands )
            | Trace.StepRejected { rule; state; _ } -> ("rejected", Some rule, state, [])
            | Trace.StepIgnored { rule; state; _ } -> ("ignored", Some rule, state, [])
            | Trace.StepUnhandled { state } -> ("unhandled", None, state, [])
          in
          let prev_status = status_of_state cur_state in
          let next_status = status_of_state state in
          let found =
            mismatches ~source ~eid ~step_idx obj ~ev_name ~outcome ~rule ~next_status ~commands
          in
          (deadline @ found, (state, if next_status <> prev_status then ts_opt else entered_ts)))

(* All the violations of one entity's records *)
let entity_violations ~source ~spec ~waiting_states ~deadlines ~now_ms (eid, records) =
  match records with
  | [] -> []
  | (_, first_obj) :: _ ->
      let initial =
        (Event_decode.initial_state spec first_obj, int_field [ "timestamp_ms"; "ts" ] first_obj)
      in
      let (cur_state, entered_ts), per_event =
        List.fold_left
          (fun (acc, found) indexed ->
            let vs, acc = check_event ~source ~spec ~waiting_states ~deadlines ~eid acc indexed in
            (acc, found @ vs))
          (initial, [])
          (List.mapi (fun step_idx record -> (step_idx, record)) records)
      in
      (* RUN-04: check if entity is still stuck in a waiting state at [now_ms] *)
      let still_waiting =
        match (entered_ts, now_ms) with
        | Some t0, Some t_now when t_now > t0 -> (
            let final_st = status_of_state cur_state in
            match deadline_for ~waiting_states deadlines final_st with
            | Some limit when t_now - t0 > limit ->
                [
                  violation ~source ~eid ~step:(List.length records) Deadline_exceeded
                    (Printf.sprintf "entity %s still in %s after %dms (limit %dms)" eid final_st
                       (t_now - t0) limit);
                ]
            | Some _ | None -> [])
        | Some _, Some _ | Some _, None | None, _ -> []
      in
      per_event @ still_waiting

let verify_jsonl ?(deadlines = []) ?now_ms ~source (raw_spec : spec) (content : string) :
    batch_report =
  let spec = Ears.Elaborate.spec raw_spec in
  let waiting_states = waiting_states_of spec in
  let entities, malformed = group_by_entity ~source content in
  let per_entity =
    List.map (entity_violations ~source ~spec ~waiting_states ~deadlines ~now_ms) entities
  in
  {
    domain = raw_spec.domain;
    files_checked = 1;
    entities_checked = List.length entities;
    events_checked = List.fold_left (fun n (_, records) -> n + List.length records) 0 entities;
    violations = malformed @ List.concat per_entity;
  }

let read_file path =
  let ic = open_in path in
  let len = in_channel_length ic in
  let s = really_input_string ic len in
  close_in ic;
  s

let verify_itf_file (spec : spec) path : batch_report =
  let content = read_file path in
  match Trace.verify_trace spec content with
  | Ok summary ->
      {
        domain = spec.domain;
        files_checked = 1;
        entities_checked = 1;
        events_checked = summary.transitions_checked;
        violations = [];
      }
  | Error vs ->
      let mapped =
        List.map
          (fun v ->
            {
              source = path;
              entity_id = Filename.basename path;
              step_index = 0;
              kind = Itf_violation;
              rule_id = None;
              message = Trace.string_of_violation v;
            })
          vs
      in
      {
        domain = spec.domain;
        files_checked = 1;
        entities_checked = 1;
        events_checked = 0;
        violations = mapped;
      }

let verify_batch ?(deadlines = []) ?now_ms (spec : spec) (path : string) : batch_report =
  let files =
    if Sys.is_directory path then
      Sys.readdir path |> Array.to_list |> List.sort String.compare
      |> List.filter_map (fun f ->
          if Filename.check_suffix f ".jsonl" || Filename.check_suffix f ".json" then
            Some (Filename.concat path f)
          else None)
    else [ path ]
  in
  let reports =
    List.map
      (fun f ->
        if Filename.check_suffix f ".jsonl" then
          verify_jsonl ~deadlines ?now_ms ~source:f spec (read_file f)
        else verify_itf_file spec f)
      files
  in
  {
    domain = spec.domain;
    files_checked = List.fold_left (fun acc r -> acc + r.files_checked) 0 reports;
    entities_checked = List.fold_left (fun acc r -> acc + r.entities_checked) 0 reports;
    events_checked = List.fold_left (fun acc r -> acc + r.events_checked) 0 reports;
    violations = List.concat_map (fun r -> r.violations) reports;
  }

let to_text (r : batch_report) : string =
  let buf = Buffer.create 512 in
  Printf.bprintf buf "Batch verify %s: %d file(s), %d entity(ies), %d event(s), %d violation(s)\n"
    r.domain r.files_checked r.entities_checked r.events_checked (List.length r.violations);
  if r.violations = [] then Buffer.add_string buf "  OK: all traces conform.\n"
  else
    List.iter
      (fun (v : violation) ->
        Printf.bprintf buf "  ERROR [%s] %s (%s #%d): %s\n" (string_of_violation_kind v.kind)
          v.source v.entity_id v.step_index v.message)
      r.violations;
  Buffer.contents buf

let to_json (r : batch_report) : Yojson.Safe.t =
  `Assoc
    [
      ("domain", `String r.domain);
      ("files_checked", `Int r.files_checked);
      ("entities_checked", `Int r.entities_checked);
      ("events_checked", `Int r.events_checked);
      ("violation_count", `Int (List.length r.violations));
      ( "violations",
        `List
          (List.map
             (fun (v : violation) ->
               `Assoc
                 [
                   ("source", `String v.source);
                   ("entity_id", `String v.entity_id);
                   ("step_index", `Int v.step_index);
                   ("kind", `String (string_of_violation_kind v.kind));
                   ("rule_id", match v.rule_id with Some id -> `String id | None -> `Null);
                   ("message", `String v.message);
                 ])
             r.violations) );
    ]
