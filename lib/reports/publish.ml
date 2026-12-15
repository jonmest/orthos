open Ears.Ast

type format = Openapi | Asyncapi | Client_ts

let format_of_string = function
  | "openapi" -> Ok Openapi
  | "asyncapi" -> Ok Asyncapi
  | "client-ts" -> Ok Client_ts
  | s ->
      Error
        (Printf.sprintf "unsupported publish format %S (supported: openapi, asyncapi, client-ts)" s)

(* --- What a client may offer --- *)

(* The rules that may accept [event] in [state]: a transition or an ignore
   whose guard can hold there ({!Ears.Ast.guard_states}), in rule order *)
let accepting_rules (spec : spec) ~state event =
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | EventDriven { event = e; guard; outcome = Transition _ | Ignore _; _ }
        when e = event && List.mem state (guard_states spec guard) ->
          Some r.id
      | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    spec.rules

(* For each state, the events some rule may accept there, with those rules *)
let actions (spec : spec) =
  List.map
    (fun state ->
      ( state,
        List.filter_map
          (fun (ev : signature) ->
            match accepting_rules spec ~state ev.sig_name with
            | [] -> None
            | ids -> Some (ev.sig_name, ids))
          spec.events ))
    spec.states

let actions_json spec =
  `Assoc
    (List.map
       (fun (state, events) ->
         ( state,
           `List
             (List.map
                (fun (ev, ids) ->
                  `Assoc [ ("event", `String ev); ("rules", Json_util.string_list ids) ])
                events) ))
       (actions spec))

(* An at-least-once event's duplicate delivery, as lint settled it (DIST-01) *)
let idempotence (findings : Ears.Finding.finding list) event =
  let about =
    List.filter
      (fun (f : Ears.Finding.finding) -> f.kind = NonIdempotent && f.about_event = Some event)
      findings
  in
  match about with
  | [] -> "proved"
  | fs when List.exists (fun (f : Ears.Finding.finding) -> f.severity = Error) fs -> "violated"
  | _ :: _ -> "unsettled"

let rec json_schema_of_ty (spec : spec) (ty : ty) : Yojson.Safe.t =
  match ty with
  | TInt -> `Assoc [ ("type", `String "integer") ]
  | TBool -> `Assoc [ ("type", `String "boolean") ]
  | TString -> `Assoc [ ("type", `String "string") ]
  | TState _ -> `Assoc [ ("type", `String "string"); ("enum", Json_util.string_list spec.states) ]
  | TRef alias ->
      `Assoc [ ("type", `String "string"); ("description", `String ("sub-machine " ^ alias)) ]
  | TEnum name -> (
      match List.find_opt (fun e -> e.enum_name = name) spec.enums with
      | Some e ->
          `Assoc [ ("type", `String "string"); ("enum", Json_util.string_list e.enum_values) ]
      | None -> `Assoc [ ("type", `String "string") ])
  | TNamed n -> (
      match (n.named_base, n.named_range) with
      | TInt, Some { lo; hi } ->
          let bounds =
            (match lo with Some l -> [ ("minimum", `Int l) ] | None -> [])
            @ match hi with Some h -> [ ("maximum", `Int h) ] | None -> []
          in
          `Assoc (("type", `String "integer") :: ("title", `String n.named_name) :: bounds)
      | ( ((TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _) as
           base),
          _ ) -> (
          match json_schema_of_ty spec base with
          | `Assoc kvs -> `Assoc (("title", `String n.named_name) :: kvs)
          | other -> other))
  | TSet et ->
      `Assoc
        [
          ("type", `String "array");
          ("uniqueItems", `Bool true);
          ("items", json_schema_of_ty spec et);
        ]
  | TMap (_, vt) ->
      `Assoc [ ("type", `String "object"); ("additionalProperties", json_schema_of_ty spec vt) ]

let object_schema (spec : spec) (fields : (string * ty) list) : Yojson.Safe.t =
  `Assoc
    [
      ("type", `String "object");
      ("properties", `Assoc (List.map (fun (k, t) -> (k, json_schema_of_ty spec t)) fields));
      ("required", `List (List.map (fun (k, _) -> `String k) fields));
    ]

let x_orthos_meta ~imported_specs (spec : spec) : Yojson.Safe.t =
  let hash =
    Ears.Spec_hash.hash
      ~imported_states:(List.map (fun (a, (s : spec)) -> (a, s.states)) imported_specs)
      spec
  in
  let terminals = match spec.terminal with Some t -> t.terminal_states | None -> [] in
  let invariants =
    List.filter_map
      (fun (r : rule) ->
        match r.kind with
        | Ubiquitous { predicate; _ } ->
            Some
              (`Assoc
                 [
                   ("id", `String r.id);
                   ("scope", `String "every");
                   ("expr", `String (string_of_expr predicate));
                 ])
        | StateDriven { state; predicate; _ } ->
            Some
              (`Assoc
                 [
                   ("id", `String r.id);
                   ("scope", `String state);
                   ("expr", `String (string_of_expr predicate));
                 ])
        | EventDriven _ | StateForbidEmit _ | Temporal _ -> None)
      spec.rules
  in
  let forbids =
    List.filter_map
      (fun (r : rule) ->
        match r.kind with
        | StateForbidEmit { state; commands; _ } ->
            Some
              (`Assoc
                 [
                   ("id", `String r.id);
                   ("state", `String state);
                   ("commands", Json_util.string_list commands);
                 ])
        | EventDriven _ | Ubiquitous _ | StateDriven _ | Temporal _ -> None)
      spec.rules
  in
  `Assoc
    [
      ("domain", `String spec.domain);
      ("entity", `String spec.entity_name);
      ("version", `Int spec.version);
      ("spec_hash", `String hash);
      ("states", Json_util.string_list spec.states);
      ("initial", `String spec.initial.init_state);
      ("terminal", Json_util.string_list terminals);
      ("invariants", `List invariants);
      ("forbid_emits", `List forbids);
      ("actions", actions_json spec);
      ( "replies",
        `List
          (List.map
             (fun (rp : reply_decl) ->
               `Assoc
                 [
                   ("command", `String rp.request);
                   ("events", Json_util.string_list rp.reply_events);
                   ("correlated_by", match rp.correlation with Some c -> `String c | None -> `Null);
                 ])
             spec.replies) );
    ]

let event_extension ?lint (spec : spec) (ev : signature) : Yojson.Safe.t =
  let rules =
    List.filter_map
      (fun (r : rule) ->
        match r.kind with
        | EventDriven { event; guard; outcome; _ } when event = ev.sig_name ->
            let kind, target, cmds =
              match outcome with
              | Transition { target; commands; _ } ->
                  ( "transition",
                    (match target with Goto s -> `String s | Stay -> `String "<stay>"),
                    List.map (fun (c : command_emit) -> `String c.cmd_name) commands )
              | Reject reason -> ("reject", `String reason, [])
              | Ignore reason -> ("ignore", `String reason, [])
            in
            Some
              (`Assoc
                 [
                   ("id", `String r.id);
                   ("guard", match guard with Some g -> `String (string_of_expr g) | None -> `Null);
                   ("outcome", `String kind);
                   ("target", target);
                   ("commands", `List cmds);
                 ])
        | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
      spec.rules
  in
  let at_least_once = List.mem ev.sig_name spec.at_least_once in
  `Assoc
    ([
       ("at_least_once", `Bool at_least_once);
       ("timeout", `Bool (List.mem ev.sig_name spec.timeout_events));
       ("rules", `List rules);
     ]
    @
    match lint with
    | Some findings when at_least_once ->
        [ ("idempotent", `String (idempotence findings ev.sig_name)) ]
    | Some _ | None -> [])

let to_openapi_json ?(imported_specs = []) ?lint (spec : spec) : Yojson.Safe.t =
  let slug = String.lowercase_ascii spec.domain in
  let paths =
    List.map
      (fun (ev : signature) ->
        let path = Printf.sprintf "/%s/{id}/events/%s" slug ev.sig_name in
        let op =
          `Assoc
            [
              ( "post",
                `Assoc
                  [
                    ("operationId", `String ("send" ^ ev.sig_name));
                    ( "summary",
                      `String (Printf.sprintf "Apply %s event to %s" ev.sig_name spec.entity_name)
                    );
                    ("x-orthos-event", event_extension ?lint spec ev);
                    ( "parameters",
                      `List
                        [
                          `Assoc
                            [
                              ("name", `String "id");
                              ("in", `String "path");
                              ("required", `Bool true);
                              ("schema", `Assoc [ ("type", `String "string") ]);
                            ];
                        ] );
                    ( "requestBody",
                      `Assoc
                        [
                          ("required", `Bool (ev.sig_params <> []));
                          ( "content",
                            `Assoc
                              [
                                ( "application/json",
                                  `Assoc
                                    [
                                      ( "schema",
                                        `Assoc
                                          [
                                            ( "$ref",
                                              `String
                                                ("#/components/schemas/" ^ ev.sig_name ^ "Event") );
                                          ] );
                                    ] );
                              ] );
                        ] );
                    ( "responses",
                      `Assoc
                        [
                          ( "200",
                            `Assoc
                              [
                                ("description", `String "Step outcome");
                                ( "content",
                                  `Assoc
                                    [
                                      ( "application/json",
                                        `Assoc
                                          [
                                            ( "schema",
                                              `Assoc
                                                [
                                                  ( "$ref",
                                                    `String
                                                      ("#/components/schemas/" ^ spec.domain
                                                     ^ "State") );
                                                ] );
                                          ] );
                                    ] );
                              ] );
                        ] );
                  ] );
            ]
        in
        (path, op))
      spec.events
  in
  let schemas =
    [ (spec.domain ^ "State", object_schema spec spec.fields) ]
    @ List.map
        (fun (ev : signature) -> (ev.sig_name ^ "Event", object_schema spec ev.sig_params))
        spec.events
    @ List.map
        (fun (cmd : signature) -> (cmd.sig_name ^ "Command", object_schema spec cmd.sig_params))
        spec.commands
  in
  `Assoc
    [
      ("openapi", `String "3.1.0");
      ( "info",
        `Assoc
          [
            ("title", `String (spec.domain ^ " Behavioral Contract"));
            ("version", `String (Printf.sprintf "%d.0.0" spec.version));
            ("x-orthos", x_orthos_meta ~imported_specs spec);
          ] );
      ("paths", `Assoc paths);
      ("components", `Assoc [ ("schemas", `Assoc schemas) ]);
    ]

let to_asyncapi_json ?(imported_specs = []) ?lint (spec : spec) : Yojson.Safe.t =
  let slug = String.lowercase_ascii spec.domain in
  let event_channels =
    List.map
      (fun (ev : signature) ->
        ( Printf.sprintf "%s.events.%s" slug ev.sig_name,
          `Assoc
            [
              ("address", `String (Printf.sprintf "%s/events/%s" slug ev.sig_name));
              ("x-orthos-event", event_extension ?lint spec ev);
              ( "messages",
                `Assoc [ (ev.sig_name, `Assoc [ ("payload", object_schema spec ev.sig_params) ]) ]
              );
            ] ))
      spec.events
  in
  let cmd_channels =
    List.map
      (fun (cmd : signature) ->
        let role =
          match List.assoc_opt cmd.sig_name spec.roles with
          | Some Persists -> `String "persists"
          | Some Irreversible -> `String "irreversible"
          | None -> `Null
        in
        let ext = List.mem_assoc cmd.sig_name spec.external_commands in
        ( Printf.sprintf "%s.commands.%s" slug cmd.sig_name,
          `Assoc
            [
              ("address", `String (Printf.sprintf "%s/commands/%s" slug cmd.sig_name));
              ("x-orthos-command", `Assoc [ ("role", role); ("external", `Bool ext) ]);
              ( "messages",
                `Assoc [ (cmd.sig_name, `Assoc [ ("payload", object_schema spec cmd.sig_params) ]) ]
              );
            ] ))
      spec.commands
  in
  `Assoc
    [
      ("asyncapi", `String "3.0.0");
      ( "info",
        `Assoc
          [
            ("title", `String (spec.domain ^ " Behavioral Contract"));
            ("version", `String (Printf.sprintf "%d.0.0" spec.version));
            ("x-orthos", x_orthos_meta ~imported_specs spec);
          ] );
      ("channels", `Assoc (event_channels @ cmd_channels));
    ]

(* --- The client module --- *)

let client_ts (spec : spec) ~hash =
  let d = spec.domain in
  let union = function
    | [] -> "never"
    | xs -> String.concat " | " (List.map Codegen.Ts_syntax.string_lit xs)
  in
  let list xs = "[" ^ String.concat ", " (List.map Codegen.Ts_syntax.string_lit xs) ^ "]" in
  let terminals = match spec.terminal with Some t -> t.terminal_states | None -> [] in
  let row (state, events) =
    Printf.sprintf "  %s: %s," (Codegen.Ts_syntax.string_lit state) (list (List.map fst events))
  in
  String.concat "\n"
    ([
       Printf.sprintf
         "// DO NOT EDIT: generated by `orthos export --to client-ts` from %s (spec %s)." d hash;
       "//";
       "// What a client may offer a user: the events some rule of the spec may accept in each";
       "// state. The backend's step still decides with the entity's data and the event's";
       "// params; an event not listed for a state is always rejected or unhandled there, so a";
       "// UI that hides it never offers an action the backend refuses for its state alone.";
       "";
       Printf.sprintf "export type %sStatus = %s;" d (union spec.states);
       Printf.sprintf "export type %sEventTag = %s;" d
         (union (List.map (fun (e : signature) -> e.sig_name) spec.events));
       "";
       Printf.sprintf "export const initialStatus: %sStatus = %s;" d
         (Codegen.Ts_syntax.string_lit spec.initial.init_state);
       Printf.sprintf "export const terminalStatuses: readonly %sStatus[] = %s;" d (list terminals);
       "";
       Printf.sprintf
         "export const possibleEvents: { readonly [S in %sStatus]: readonly %sEventTag[] } = {" d d;
     ]
    @ List.map row (actions spec)
    @ [
        "};";
        "";
        "/** Whether some rule may accept the event in the state. */";
        Printf.sprintf "export function mayAccept(status: %sStatus, event: %sEventTag): boolean {" d
          d;
        "  return possibleEvents[status].includes(event);";
        "}";
        "";
      ])

let generate ?(imported_specs = []) ?lint fmt spec =
  let json j = Yojson.Safe.pretty_to_string j ^ "\n" in
  match fmt with
  | Openapi -> json (to_openapi_json ~imported_specs ?lint spec)
  | Asyncapi -> json (to_asyncapi_json ~imported_specs ?lint spec)
  | Client_ts ->
      client_ts spec
        ~hash:
          (Ears.Spec_hash.hash
             ~imported_states:(List.map (fun (a, (s : spec)) -> (a, s.states)) imported_specs)
             spec)
