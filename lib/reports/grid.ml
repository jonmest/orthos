open Ears.Ast

(* Columns per table: more would not stay readable in a narrow viewport *)
let max_columns = 6

type handling = Moves_to of string | Stays | Rejects | Ignores

let handlers spec ~state ~event =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { event = e; guard; outcome; _ } when e = event ->
          if List.mem state (guard_states spec guard) then
            let handling =
              match outcome with
              | Transition { target = Stay; _ } -> Stays
              | Transition { target = Goto next; _ } when next = state -> Stays
              | Transition { target = Goto next; _ } -> Moves_to next
              | Reject _ -> Rejects
              | Ignore _ -> Ignores
            in
            Some (rule.id, handling)
          else None
      | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    spec.rules

let entry (id, handling) =
  let what =
    match handling with
    | Moves_to next -> "→ " ^ next
    | Stays -> "stay"
    | Rejects -> "reject"
    | Ignores -> "ignore"
  in
  Printf.sprintf "`%s` %s" id what

let cell spec ~gaps ~state ~event =
  let text =
    match handlers spec ~state ~event with
    | [] -> "—"
    | rules -> String.concat "<br>" (List.map entry rules)
  in
  if List.mem (state, event) gaps then text ^ " ⚠" else text

let row_label spec ~unreachable state =
  let marks =
    (if state = spec.initial.init_state then [ "initial" ] else [])
    @ (if List.mem state (terminal_states spec) then [ "terminal" ] else [])
    @ if List.mem state unreachable then [ "not reached" ] else []
  in
  match marks with
  | [] -> state
  | marks -> Printf.sprintf "%s (%s)" state (String.concat ", " marks)

let rec chunks n = function
  | [] -> []
  | xs ->
      let head = List.filteri (fun i _ -> i < n) xs in
      let rest = List.filteri (fun i _ -> i >= n) xs in
      head :: chunks n rest

let table spec ~gaps ~unreachable events =
  let row cells = "| " ^ String.concat " | " cells ^ " |\n" in
  row ("State" :: List.map (fun e -> "`" ^ e ^ "`") events)
  ^ row ("---" :: List.map (fun _ -> "---") events)
  ^ String.concat ""
      (List.map
         (fun state ->
           row
             (row_label spec ~unreachable state
             :: List.map (fun event -> cell spec ~gaps ~state ~event) events))
         spec.states)

let legend ~gaps =
  "→ State: transition · stay: a transition that keeps the state · reject · ignore · —: no rule \
   handles the event in that state"
  ^ if gaps = [] then "" else " · ⚠: some inputs fall through the rules' guards"

let markdown ?(gaps = []) ?(unreachable = []) (spec : spec) =
  match List.map (fun s -> s.sig_name) spec.events with
  | [] -> ""
  | events ->
      String.concat "\n" (List.map (table spec ~gaps ~unreachable) (chunks max_columns events))
      ^ "\n" ^ legend ~gaps ^ "\n"
