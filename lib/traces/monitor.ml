open Ears.Ast
open Event_decode

type alert = {
  entity_id : string;
  step_index : int;
  kind : Batch_verify.violation_kind;
  rule_id : string option;
  message : string;
  recent_events : string list;
}

type summary = {
  domain : string;
  entities_tracked : int;
  events_processed : int;
  alerts_emitted : int;
}

type entity_slot = {
  mutable state : (string * Trace.value) list;
  mutable step_count : int;
  mutable entered_ts : int option;
  mutable recent : string list;
}

type t = {
  spec : spec;
  waiting_states : string list;
  deadlines : Batch_verify.deadline_spec list;
  trace_window : int;
  entities : (string, entity_slot) Hashtbl.t;
  mutable events_processed : int;
  mutable alerts_emitted : int;
}

let create ?(deadlines = []) ?(trace_window = 20) (raw_spec : spec) : t =
  let spec = Ears.Elaborate.spec raw_spec in
  {
    spec;
    waiting_states = Event_decode.waiting_states_of spec;
    deadlines;
    trace_window;
    entities = Hashtbl.create 64;
    events_processed = 0;
    alerts_emitted = 0;
  }

let deadline_for m st = Batch_verify.deadline_for ~waiting_states:m.waiting_states m.deadlines st

let init_slot m obj =
  let state = Event_decode.initial_state m.spec obj in
  { state; step_count = 0; entered_ts = int_field [ "timestamp_ms"; "ts" ] obj; recent = [] }

let trim_recent window xs =
  let len = List.length xs in
  if len <= window then xs
  else
    let rec drop n = function [] -> [] | _ :: tl when n > 0 -> drop (n - 1) tl | l -> l in
    drop (len - window) xs

let make_alert ?rule_id ~entity_id ~step_index ~recent kind message =
  { entity_id; step_index; kind; rule_id; message; recent_events = recent }

let deadline_alert m slot ~eid ~step_idx ts_opt =
  match (slot.entered_ts, ts_opt) with
  | Some t0, Some t1 when t1 > t0 -> (
      let cur_st = status_of_state slot.state in
      match deadline_for m cur_st with
      | Some limit when t1 - t0 > limit ->
          Some
            (make_alert ~entity_id:eid ~step_index:step_idx ~recent:slot.recent Deadline_exceeded
               (Printf.sprintf "entity %s stayed in %s for %dms (limit %dms)" eid cur_st (t1 - t0)
                  limit))
      | Some _ | None -> None)
  | Some _, Some _ | Some _, None | None, _ -> None

(* The observed fields of the event, when the log has them, against what the spec did *)
let mismatch_alerts obj ~eid ~step_idx ~recent ~ev_name ~outcome ~rule ~next_st ~commands =
  let mismatch ?rule_id kind message =
    Some (make_alert ?rule_id ~entity_id:eid ~step_index:step_idx ~recent kind message)
  in
  let outcome_alert =
    match string_field [ "outcome"; "orthos.outcome" ] obj with
    | Some exp when String.lowercase_ascii exp <> outcome ->
        mismatch ?rule_id:rule Outcome_mismatch
          (Printf.sprintf "event %s: observed outcome %S, spec produced %S" ev_name exp outcome)
    | Some _ | None -> None
  in
  let rule_alert =
    match string_field [ "rule"; "orthos.rule_id" ] obj with
    | Some exp when Some exp <> rule ->
        mismatch ?rule_id:rule Rule_mismatch
          (Printf.sprintf "event %s: observed rule %S, spec fired %s" ev_name exp
             (Option.value rule ~default:"none"))
    | Some _ | None -> None
  in
  let target_alert =
    match string_field [ "to"; "orthos.to" ] obj with
    | Some exp when exp <> next_st ->
        mismatch ?rule_id:rule Target_mismatch
          (Printf.sprintf "event %s: observed target %S, spec reached %S" ev_name exp next_st)
    | Some _ | None -> None
  in
  let commands_alert =
    match string_list_field [ "commands"; "orthos.commands" ] obj with
    | Some exp when exp <> commands ->
        mismatch ?rule_id:rule Command_mismatch
          (Printf.sprintf "event %s: observed commands [%s], spec emitted [%s]" ev_name
             (String.concat ", " exp) (String.concat ", " commands))
    | Some _ | None -> None
  in
  List.filter_map Fun.id [ outcome_alert; rule_alert; target_alert; commands_alert ]

(* Run the event of a log line through the spec: the alerts for what disagrees, and the entity's
   new state *)
let step_event m slot obj ~eid ~step_idx ~ts_opt ev_name =
  let params = Event_decode.params m.spec ev_name obj in
  slot.recent <- trim_recent m.trace_window (slot.recent @ [ ev_name ]);
  slot.step_count <- step_idx + 1;
  match Trace.eval_step m.spec ~state:slot.state ~event:ev_name ~params with
  | Error err ->
      [
        make_alert ~entity_id:eid ~step_index:step_idx ~recent:slot.recent Eval_error
          (Trace.string_of_eval_error err);
      ]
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
      let prev_st = status_of_state slot.state in
      let next_st = status_of_state state in
      let alerts =
        mismatch_alerts obj ~eid ~step_idx ~recent:slot.recent ~ev_name ~outcome ~rule ~next_st
          ~commands
      in
      slot.state <- state;
      if next_st <> prev_st then slot.entered_ts <- ts_opt;
      alerts

let process_object m obj =
  m.events_processed <- m.events_processed + 1;
  let eid =
    Option.value (string_field [ "entity_id"; "orthos.entity"; "id" ] obj) ~default:"default"
  in
  let slot =
    match Hashtbl.find_opt m.entities eid with
    | Some s -> s
    | None ->
        let s = init_slot m obj in
        Hashtbl.add m.entities eid s;
        s
  in
  let step_idx = slot.step_count in
  let ts_opt = int_field [ "timestamp_ms"; "ts" ] obj in
  let deadline = Option.to_list (deadline_alert m slot ~eid ~step_idx ts_opt) in
  let stepped =
    match string_field [ "event"; "orthos.event" ] obj with
    | None ->
        [
          make_alert ~entity_id:eid ~step_index:step_idx ~recent:slot.recent Parse_error
            "missing `event` field";
        ]
    | Some ev_name -> step_event m slot obj ~eid ~step_idx ~ts_opt ev_name
  in
  deadline @ stepped

let process_line (m : t) (raw_line : string) : alert list =
  let line = String.trim raw_line in
  if line = "" then []
  else
    let alerts =
      match Yojson.Safe.from_string line with
      | exception Yojson.Json_error msg ->
          [
            make_alert ~entity_id:"?" ~step_index:m.events_processed ~recent:[] Parse_error
              ("invalid JSON: " ^ msg);
          ]
      | `Assoc obj -> process_object m obj
      | _ ->
          [
            make_alert ~entity_id:"?" ~step_index:m.events_processed ~recent:[] Parse_error
              "expected JSON object";
          ]
    in
    m.alerts_emitted <- m.alerts_emitted + List.length alerts;
    alerts

let summary (m : t) : summary =
  {
    domain = m.spec.domain;
    entities_tracked = Hashtbl.length m.entities;
    events_processed = m.events_processed;
    alerts_emitted = m.alerts_emitted;
  }

let run_channel (m : t) (ic : in_channel) ~(on_alert : alert -> unit) : summary =
  (try
     while true do
       let line = input_line ic in
       List.iter on_alert (process_line m line)
     done
   with End_of_file -> ());
  summary m

let alert_to_text (a : alert) : string =
  Printf.sprintf "ALERT [%s] entity=%s step=%d rule=%s: %s (trace: %s)"
    (Batch_verify.string_of_violation_kind a.kind)
    a.entity_id a.step_index
    (Option.value a.rule_id ~default:"-")
    a.message
    (String.concat " -> " a.recent_events)

let alert_to_json (a : alert) : Yojson.Safe.t =
  `Assoc
    [
      ("type", `String "alert");
      ("entity_id", `String a.entity_id);
      ("step_index", `Int a.step_index);
      ("kind", `String (Batch_verify.string_of_violation_kind a.kind));
      ("rule_id", match a.rule_id with Some r -> `String r | None -> `Null);
      ("message", `String a.message);
      ("recent_events", `List (List.map (fun e -> `String e) a.recent_events));
    ]

let summary_to_json (s : summary) : Yojson.Safe.t =
  `Assoc
    [
      ("type", `String "summary");
      ("domain", `String s.domain);
      ("entities_tracked", `Int s.entities_tracked);
      ("events_processed", `Int s.events_processed);
      ("alerts_emitted", `Int s.alerts_emitted);
    ]
