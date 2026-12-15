open Ears.Ast

type forbidden = {
  kind : string;
  rule_id : string option;
  message : string;
  count : int;
  entities : string list;
}

type fired = { rule : rule; description : string; times : int }

type t = {
  domain : string;
  entities : int;
  events : int;
  forbidden : forbidden list;
  rules : fired list;
  states_unseen : string list;
  commands_unseen : string list;
  events_unseen : string list;
}

let shown_entities = 3

(* One thing production did that the spec forbids; [key] groups the same
   behaviour across entities, [message] is the first example *)
type sighting = {
  s_kind : string;
  s_rule : string option;
  key : string;
  s_message : string;
  entity : string;
}

let describe_rule (r : rule) =
  match r.kind with
  | EventDriven { event; outcome; _ } ->
      let does =
        match outcome with
        | Transition { target = Goto s; _ } -> "transition to " ^ s
        | Transition { target = Stay; _ } -> "stay"
        | Reject reason -> Printf.sprintf "reject (%s)" reason
        | Ignore reason -> Printf.sprintf "ignore (%s)" reason
      in
      Some (Printf.sprintf "on %s: %s" event does)
  | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None

(* --- Recorded values against the invariants --- *)

let after_fields obj =
  match Event_decode.assoc_first [ "after"; "next_state" ] obj with
  | Some (`Assoc kvs) -> kvs
  | Some _ | None -> []

(* The post-state the record shows: the replayed one, with the recorded
   status and field values over it *)
let recorded_state (spec : spec) obj replayed =
  let after = after_fields obj in
  let status = Event_decode.string_field [ "to"; "orthos.to" ] obj in
  List.map
    (fun (name, v) ->
      if name = state_field then
        match status with Some s -> (name, Trace.VState s) | None -> (name, v)
      else
        match (List.assoc_opt name spec.fields, List.assoc_opt name after) with
        | Some ty, Some j -> (
            match Event_decode.decode_value ty j with Some d -> (name, d) | None -> (name, v))
        | Some _, None | None, _ -> (name, v))
    replayed

let invariant_breaks (spec : spec) ~eid ~event obj replayed =
  if after_fields obj = [] then []
  else
    let env = recorded_state spec obj replayed in
    let status = Event_decode.status_of_state env in
    let breaks predicate =
      match Trace_eval.eval_bool ~states:spec.states ~env predicate with
      | Ok holds -> not holds
      | Error _ -> false
    in
    let shown =
      String.concat ", "
        (List.map (fun (k, j) -> k ^ " = " ^ Yojson.Safe.to_string j) (after_fields obj))
    in
    List.filter_map
      (fun (r : rule) ->
        let broken =
          match r.kind with
          | Ubiquitous { predicate; _ } -> breaks predicate
          | StateDriven { state; predicate; _ } -> state = status && breaks predicate
          | StateForbidEmit _ | Temporal _ | EventDriven _ -> false
        in
        if broken then
          Some
            {
              s_kind = "invariant";
              s_rule = Some r.id;
              key = r.id ^ "/" ^ event;
              s_message = Printf.sprintf "after %s, recorded %s" event shown;
              entity = eid;
            }
        else None)
      spec.rules

(* --- Replay: what the spec does with the log's events --- *)

type seen = {
  fired : (string, int) Hashtbl.t;
  states : (string, unit) Hashtbl.t;
  commands : (string, unit) Hashtbl.t;
  events : (string, unit) Hashtbl.t;
  mutable visited : (string * Trace.value) list list;  (** as the log records them, latest first *)
}

let replay_entity spec seen (eid, records) =
  match records with
  | [] -> []
  | (_, first) :: _ ->
      let state0 = Event_decode.initial_state spec first in
      Hashtbl.replace seen.states (Event_decode.status_of_state state0) ();
      seen.visited <- state0 :: seen.visited;
      let step (state, found) (_, obj) =
        match Event_decode.string_field [ "event"; "orthos.event" ] obj with
        | None -> (state, found)
        | Some event -> (
            Hashtbl.replace seen.events event ();
            let params = Event_decode.params spec event obj in
            match Trace.eval_step spec ~state ~event ~params with
            | Error _ -> (state, found)
            | Ok res ->
                let rule, next =
                  match res with
                  | Trace.StepTransitioned { rule; state; commands } ->
                      List.iter
                        (fun (c : Trace.emitted_command) ->
                          Hashtbl.replace seen.commands c.cmd_name ())
                        commands;
                      (Some rule, state)
                  | Trace.StepRejected { rule; state; _ } | Trace.StepIgnored { rule; state; _ } ->
                      (Some rule, state)
                  | Trace.StepUnhandled { state } -> (None, state)
                in
                Option.iter
                  (fun r ->
                    Hashtbl.replace seen.fired r
                      (1 + Option.value (Hashtbl.find_opt seen.fired r) ~default:0))
                  rule;
                Hashtbl.replace seen.states (Event_decode.status_of_state next) ();
                seen.visited <- recorded_state spec obj next :: seen.visited;
                (next, found @ invariant_breaks spec ~eid ~event obj next))
      in
      snd (List.fold_left step (state0, []) records)

(* --- Grouping --- *)

let group sightings =
  let order = ref [] in
  let table = Hashtbl.create 16 in
  List.iter
    (fun s ->
      let k = (s.s_kind, s.s_rule, s.key) in
      match Hashtbl.find_opt table k with
      | Some (first, n, eids) ->
          let eids = if List.mem s.entity eids then eids else s.entity :: eids in
          Hashtbl.replace table k (first, n + 1, eids)
      | None ->
          order := k :: !order;
          Hashtbl.replace table k (s, 1, [ s.entity ]))
    sightings;
  List.rev_map
    (fun k ->
      let first, count, eids = Hashtbl.find table k in
      let eids = List.rev eids in
      {
        kind = first.s_kind;
        rule_id = first.s_rule;
        message = first.s_message;
        count;
        entities = List.filteri (fun i _ -> i < shown_entities) eids;
      })
    !order
  |> List.stable_sort (fun a b -> Int.compare b.count a.count)

let of_violation (v : Batch_verify.violation) =
  let kind = Batch_verify.string_of_violation_kind v.kind in
  let key =
    match v.kind with
    | Parse_error -> kind
    | Outcome_mismatch | Rule_mismatch | Target_mismatch | Command_mismatch | Deadline_exceeded
    | Itf_violation | Eval_error ->
        v.message
  in
  { s_kind = kind; s_rule = v.rule_id; key; s_message = v.message; entity = v.entity_id }

let fresh () =
  {
    fired = Hashtbl.create 16;
    states = Hashtbl.create 16;
    commands = Hashtbl.create 16;
    events = Hashtbl.create 16;
    visited = [];
  }

let replay ~source spec content =
  let entities, _ = Batch_verify.group_by_entity ~source content in
  let seen = fresh () in
  let invariants = List.concat_map (replay_entity spec seen) entities in
  (seen, invariants)

let visited ~source raw_spec content =
  let seen, _ = replay ~source (Ears.Elaborate.spec raw_spec) content in
  List.rev seen.visited

let compare ~source raw_spec content =
  let spec = Ears.Elaborate.spec raw_spec in
  let report = Batch_verify.verify_jsonl ~source raw_spec content in
  let seen, invariants = replay ~source spec content in
  let unseen table names = List.filter (fun n -> not (Hashtbl.mem table n)) names in
  let names = List.map (fun (s : signature) -> s.sig_name) in
  {
    domain = spec.domain;
    entities = report.entities_checked;
    events = report.events_checked;
    forbidden = group (List.map of_violation report.violations @ invariants);
    rules =
      List.filter_map
        (fun (r : rule) ->
          Option.map
            (fun description ->
              {
                rule = r;
                description;
                times = Option.value (Hashtbl.find_opt seen.fired r.id) ~default:0;
              })
            (describe_rule r))
        spec.rules;
    states_unseen = unseen seen.states spec.states;
    commands_unseen = unseen seen.commands (names spec.commands);
    events_unseen = unseen seen.events (names spec.events);
  }

let never_fired t = List.filter (fun f -> f.times = 0) t.rules

(* --- Rendering --- *)

let is_transition (f : fired) =
  match f.rule.kind with
  | EventDriven { outcome = Transition _; _ } -> true
  | EventDriven { outcome = Reject _ | Ignore _; _ }
  | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
      false

let to_text t =
  let b = Buffer.create 1024 in
  let line fmt = Printf.ksprintf (fun s -> Buffer.add_string b (s ^ "\n")) fmt in
  line "%s against the log: %d entities, %d events" t.domain t.entities t.events;
  line "";
  if t.forbidden = [] then line "Production did nothing the spec forbids."
  else (
    line "Production did what the spec forbids (a bug, or a wrong spec):";
    List.iter
      (fun f ->
        line "  [%s%s] %s" f.kind
          (match f.rule_id with Some id -> " " ^ id | None -> "")
          f.message;
        line "    %d time%s; entities: %s" f.count
          (if f.count = 1 then "" else "s")
          (String.concat ", " f.entities))
      t.forbidden);
  let never = never_fired t in
  let transitions, nets = List.partition is_transition never in
  line "";
  if transitions = [] && t.states_unseen = [] && t.commands_unseen = [] && t.events_unseen = [] then
    line "The log exercised every transition, state, command and event of the spec."
  else (
    line "The spec allows what the log never exercised (should it be forbidden?):";
    List.iter (fun f -> line "  [%s] %s: never fired" f.rule.id f.description) transitions;
    let list what = function
      | [] -> ()
      | xs -> line "  %s never seen: %s" what (String.concat ", " xs)
    in
    list "states" t.states_unseen;
    list "commands" t.commands_unseen;
    list "events" t.events_unseen);
  if nets <> [] then (
    line "";
    line "Reject and ignore rules the log never needed:";
    List.iter (fun f -> line "  [%s] %s" f.rule.id f.description) nets);
  (match List.filter (fun f -> f.times > 0) t.rules with
  | [] -> ()
  | fired ->
      line "";
      line "Rules fired:";
      List.iter
        (fun f ->
          line "  [%s] %s: %d time%s" f.rule.id f.description f.times
            (if f.times = 1 then "" else "s"))
        fired);
  Buffer.contents b

let to_json t : Yojson.Safe.t =
  let strings xs = `List (List.map (fun s -> `String s) xs) in
  `Assoc
    [
      ("domain", `String t.domain);
      ("entities", `Int t.entities);
      ("events", `Int t.events);
      ( "forbidden",
        `List
          (List.map
             (fun f ->
               `Assoc
                 [
                   ("kind", `String f.kind);
                   ("rule_id", match f.rule_id with Some id -> `String id | None -> `Null);
                   ("message", `String f.message);
                   ("count", `Int f.count);
                   ("entities", strings f.entities);
                 ])
             t.forbidden) );
      ( "rules",
        `List
          (List.map
             (fun f ->
               `Assoc
                 [
                   ("id", `String f.rule.id);
                   ("description", `String f.description);
                   ("fired", `Int f.times);
                   ("transition", `Bool (is_transition f));
                 ])
             t.rules) );
      ("states_unseen", strings t.states_unseen);
      ("commands_unseen", strings t.commands_unseen);
      ("events_unseen", strings t.events_unseen);
    ]
