open Ears.Ast
open Ears.Finding

let is_timeout_event (spec : spec) ev = List.mem ev spec.timeout_events || ev = "TimerFired"

let terminal_states (spec : spec) =
  match spec.terminal with None -> [] | Some t -> t.terminal_states

let check (spec : spec) =
  if spec.replies = [] then []
  else
    let reply_cmds = List.map (fun (r : reply_decl) -> r.request) spec.replies in
    let terminals = terminal_states spec in
    (* Waiting states: non-terminal target states of transitions that emit a
       command with [replies]. *)
    let waiting = Hashtbl.create 16 in
    let record st cmd rule_id =
      if (not (List.mem st terminals)) && not (List.mem st spec.waits_indefinitely) then
        let prev = Option.value (Hashtbl.find_opt waiting st) ~default:[] in
        if not (List.exists (fun (c, _) -> c = cmd) prev) then
          Hashtbl.replace waiting st ((cmd, rule_id) :: prev)
    in
    List.iter
      (fun (r : rule) ->
        match r.kind with
        | EventDriven { outcome = Transition { target; commands; _ }; guard; _ } ->
            let emitted_replies =
              List.filter_map
                (fun (c : command_emit) ->
                  if List.mem c.cmd_name reply_cmds then Some c.cmd_name else None)
                commands
            in
            if emitted_replies <> [] then
              let targets =
                match target with
                | Goto st -> [ st ]
                | Stay -> (
                    match Option.bind guard (pinned_state spec) with
                    | Some st -> [ st ]
                    | None -> [])
              in
              List.iter
                (fun st -> List.iter (fun cmd -> record st cmd r.id) emitted_replies)
                targets
        | EventDriven { outcome = Reject _ | Ignore _; _ }
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
            ())
      spec.rules;
    let has_timeout_in st =
      List.exists
        (fun (r : rule) ->
          match r.kind with
          | EventDriven { event; guard; outcome = Transition _; _ } when is_timeout_event spec event
            -> (
              match Option.bind guard (pinned_state spec) with Some s -> s = st | None -> true)
          | EventDriven { outcome = Transition _ | Reject _ | Ignore _; _ }
          | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
              false)
        spec.rules
    in
    List.filter_map
      (fun st ->
        match Hashtbl.find_opt waiting st with
        | Some entries when not (has_timeout_in st) ->
            let entries = List.rev entries in
            let cmds = String.concat ", " (List.map fst entries) in
            let rule_ids = List.sort_uniq String.compare (List.map snd entries) in
            Some
              (make Note MissingTimeout rule_ids ~state:st
                 (Printf.sprintf
                    "waiting state %s (entered after emitting %s) has no timeout handler: add a \
                     TimerFired or `timeout` event transition, or mark `waits indefinitely %s`"
                    st cmds st))
        | _ -> None)
      spec.states
