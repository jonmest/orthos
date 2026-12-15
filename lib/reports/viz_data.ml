open Ears.Ast

let fields_json (spec : spec) : Yojson.Basic.t =
  `List
    (List.map
       (fun (fname, fty) ->
         `Assoc
           [
             ("name", `String fname);
             ( "type",
               (* A payload field names the states that hold it *)
               `String
                 (Pretty.pretty_ty fty
                 ^
                 match field_scope spec fname with
                 | Some states -> " (in " ^ String.concat ", " states ^ ")"
                 | None -> "") );
           ])
       spec.fields)

let invariants_json (spec : spec) : Yojson.Basic.t =
  `List
    (List.filter_map
       (fun r ->
         match r.kind with
         | Ubiquitous { predicate; _ } ->
             Some
               (`Assoc
                  [
                    ("id", `String r.id);
                    ("state", `Null);
                    ("expr", `String (string_of_expr predicate));
                  ])
         | StateDriven { state; predicate; _ } ->
             Some
               (`Assoc
                  [
                    ("id", `String r.id);
                    ("state", `String state);
                    ("expr", `String (string_of_expr predicate));
                  ])
         | StateForbidEmit _ | EventDriven _ | Temporal _ -> None)
       spec.rules)

let forbids_json (spec : spec) : Yojson.Basic.t =
  `List
    (List.filter_map
       (fun r ->
         match r.kind with
         | StateForbidEmit { state; commands; _ } ->
             Some
               (`Assoc
                  [
                    ("id", `String r.id);
                    ("state", `String state);
                    ("commands", Json_util.string_list commands);
                  ])
         | Ubiquitous _ | StateDriven _ | EventDriven _ | Temporal _ -> None)
       spec.rules)

let event_fields r event params guard =
  [
    ("id", `String r.id);
    ("event", `String event);
    ("params", `String (List.map fst params |> String.concat ", "));
    ("guard", `String (match guard with Some g -> string_of_expr g | None -> "true"));
  ]

(* Transitions are edges; a reject or ignore is shown on its source
   states instead, since it does not change the state *)
let transitions_json (spec : spec) : Yojson.Basic.t =
  let sources = guard_states spec in
  `List
    (List.concat_map
       (fun r ->
         match r.kind with
         | EventDriven
             { event; params; guard; outcome = Transition { target; updates; commands }; _ } ->
             let updates_json =
               `List
                 (List.map
                    (fun (k, v) -> `String (Printf.sprintf "%s = %s" k (string_of_expr v)))
                    updates)
             in
             let cmds_json = `List (List.map (fun c -> `String (Pretty.pretty_cmd c)) commands) in
             List.map
               (fun src ->
                 `Assoc
                   (event_fields r event params guard
                   @ [
                       ("from", `String src);
                       ("to", `String (match target with Goto state -> state | Stay -> src));
                       ("updates", updates_json);
                       ("commands", cmds_json);
                     ]))
               (sources guard)
         | EventDriven { outcome = Reject _ | Ignore _; _ }
         | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
             [])
       spec.rules)

let declines_json (spec : spec) : Yojson.Basic.t =
  let sources = guard_states spec in
  `List
    (List.filter_map
       (fun r ->
         let decline event params guard kind reason =
           Some
             (`Assoc
                (event_fields r event params guard
                @ [
                    ("kind", `String kind);
                    ("reason", `String reason);
                    ("from", Json_util.string_list (sources guard));
                  ]))
         in
         match r.kind with
         | EventDriven { event; params; guard; outcome = Reject reason; _ } ->
             decline event params guard "rejected" reason
         | EventDriven { event; params; guard; outcome = Ignore reason; _ } ->
             decline event params guard "ignored" reason
         | EventDriven { outcome = Transition _; _ }
         | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
             None)
       spec.rules)

let definitions_json (spec : spec) : Yojson.Basic.t =
  `List
    (List.map
       (fun p ->
         `Assoc
           [
             ( "signature",
               `String
                 (Printf.sprintf "%s(%s)" p.pred_name
                    (List.map (fun (x, t) -> x ^ ": " ^ string_of_ty t) p.pred_params
                    |> String.concat ", ")) );
             ("expr", `String (string_of_expr p.pred_body));
           ])
       spec.predicates)

let enums_json (spec : spec) : Yojson.Basic.t =
  `List
    (List.map
       (fun e ->
         `Assoc [ ("name", `String e.enum_name); ("values", Json_util.string_list e.enum_values) ])
       spec.enums)

let initial_json (spec : spec) : Yojson.Basic.t =
  `Assoc
    [
      ("state", `String spec.initial.init_state);
      ( "where",
        match spec.initial.init_where with Some p -> `String (string_of_expr p) | None -> `Null );
    ]

let spec_to_json (spec : spec) : Yojson.Basic.t =
  `Assoc
    [
      ("domain", `String spec.domain);
      ("entity", `String spec.entity_name);
      ("states", Json_util.string_list spec.states);
      ("initial", initial_json spec);
      ("fields", fields_json spec);
      ("enums", enums_json spec);
      ("definitions", definitions_json spec);
      ("invariants", invariants_json spec);
      ("forbids", forbids_json spec);
      ("transitions", transitions_json spec);
      ("declines", declines_json spec);
    ]
