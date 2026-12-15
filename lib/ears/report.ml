let version = 1

type located = { file : string; finding : Finding.finding }

(* A value's type tag and payload; collection members are typed values *)
let rec value_json : Finding.value -> string * Yojson.Safe.t = function
  | Int n -> ("int", `Int n)
  | Bool b -> ("bool", `Bool b)
  | String s -> ("string", `String s)
  | State s -> ("state", `String s)
  | Enum (e, v) -> ("enum", `String (e ^ "::" ^ v))
  | Set members -> ("set", `List (List.map typed_json members))
  | Map entries ->
      ( "map",
        `List
          (List.map
             (fun (k, v) -> `Assoc [ ("key", typed_json k); ("value", typed_json v) ])
             entries) )
  | Opaque s -> ("opaque", `String s)

and typed_json value =
  let ty, v = value_json value in
  `Assoc [ ("type", `String ty); ("value", v) ]

let witness_json w =
  `List
    (List.map
       (fun (name, value) ->
         let ty, v = value_json value in
         `Assoc [ ("name", `String name); ("type", `String ty); ("value", v) ])
       w)

let outcome_json : Finding.step_outcome -> (string * Yojson.Safe.t) list = function
  | Transitioned id -> [ ("outcome", `String "transitioned"); ("rule", `String id) ]
  | Rejected id -> [ ("outcome", `String "rejected"); ("rule", `String id) ]
  | Ignored id -> [ ("outcome", `String "ignored"); ("rule", `String id) ]
  | Unhandled -> [ ("outcome", `String "unhandled"); ("rule", `Null) ]

(* A pure-function call: [{"fn": ..., "args": [typed...], "result": typed}] *)
let call_json ({ fn; args; result } : Finding.call) : Yojson.Safe.t =
  `Assoc
    [
      ("fn", `String fn); ("args", `List (List.map typed_json args)); ("result", typed_json result);
    ]

(* A step lists only the fields its state changed, and the names of those it no longer has (a
   field of some states only, once the status leaves them): with the full initial state, that
   determines every state of the path *)
let step_json ~(before : Finding.witness) (step : Finding.step) : Yojson.Safe.t =
  let removed =
    List.filter_map
      (fun (name, _) -> if List.mem_assoc name step.state then None else Some (`String name))
      before
  in
  `Assoc
    ([ ("event", `String step.event); ("params", witness_json step.params) ]
    @ outcome_json step.outcome
    @ [
        ( "commands",
          `List
            (List.map
               (fun (c : Finding.emitted) ->
                 `Assoc [ ("name", `String c.command); ("args", witness_json c.args) ])
               step.commands) );
        ("changes", witness_json (List.filter (fun field -> not (List.mem field before)) step.state));
      ]
    @ (match removed with [] -> [] | removed -> [ ("removed", `List removed) ])
    @ match step.calls with [] -> [] | calls -> [ ("calls", `List (List.map call_json calls)) ])

let counterexample_json (c : Finding.counterexample) : Yojson.Safe.t =
  `Assoc
    ((match c.config with [] -> [] | config -> [ ("config", witness_json config) ])
    @ [
        ("initial", witness_json c.initial);
        ( "steps",
          `List
            (List.rev
               (snd
                  (List.fold_left
                     (fun (before, steps) (step : Finding.step) ->
                       (step.state, step_json ~before step :: steps))
                     (c.initial, []) c.steps))) );
      ])

(* Trace positions flatten to the ITF indices involved: none for the whole
   trace, one for a state, two (from, to) for a step *)
let trace_states_json : Finding.trace_position -> Yojson.Safe.t = function
  | Whole_trace -> `List []
  | At_state i -> `List [ `Int i ]
  | At_step { from_state; to_state } -> `List [ `Int from_state; `Int to_state ]

let option_json f = function Some x -> f x | None -> `Null

let finding_json { file; finding = f } : Yojson.Safe.t =
  `Assoc
    [
      ("severity", `String (Finding.string_of_severity f.severity));
      ("kind", `String (Finding.string_of_kind f.kind));
      ("rules", `List (List.map (fun id -> `String id) f.rule_ids));
      ("file", `String file);
      ("line", option_json (fun l -> `Int l) f.line);
      ("message", `String f.message);
      ("state", option_json (fun s -> `String s) f.about_state);
      ("event", option_json (fun e -> `String e) f.about_event);
      ("witness", option_json witness_json f.witness);
      ("trace_states", option_json trace_states_json f.trace);
      ("counterexample", option_json counterexample_json f.counterexample);
      ("other_order", option_json counterexample_json f.other_order);
      ( "suggestion",
        option_json
          (fun (s : Finding.suggestion) ->
            `Assoc [ ("invariant", `String s.invariant); ("stateable", `Bool s.stateable) ])
          f.suggestion );
    ]

let subject_json : Finding.subject -> string * Yojson.Safe.t = function
  | Rule id -> ("rule", `String id)
  | Obligation resource -> ("obligation", `String resource)
  | Correlation command -> ("correlation", `String command)

let level_json (level : Finding.level) =
  ("level", `String (Finding.string_of_level level))
  ::
  (match level with
  | Proved how -> [ ("method", `String (Finding.string_of_proof_method how)) ]
  | Bounded depth -> [ ("depth", `Int depth) ]
  | Violated -> [])

let evidence_json ?(assumes = []) ({ subject; level } : Finding.evidence) =
  `Assoc
    ((subject_json subject :: level_json level)
    @
    match assumes with
    | [] -> []
    | fns -> [ ("assumes", `List (List.map (fun f -> `String f) fns)) ])

let to_json ~command ~file ?trace ?evidence ?(assumes = []) ~ok located : Yojson.Safe.t =
  let findings = List.map (fun l -> l.finding) located in
  let count fs = `Int (List.length fs) in
  `Assoc
    ([
       ("version", `Int version);
       ("command", `String command);
       ("file", `String file);
       ("trace", option_json (fun t -> `String t) trace);
       ("ok", `Bool ok);
       ( "summary",
         `Assoc
           [
             ("errors", count (Finding.errors findings));
             ("warnings", count (Finding.warnings findings));
             ("notes", count (Finding.notes findings));
           ] );
       ("findings", `List (List.map finding_json located));
     ]
    @
    match evidence with
    | None -> []
    | Some es ->
        let about f = List.filter (fun (e : Finding.evidence) -> f e.subject) es in
        let rules =
          about (function Finding.Rule _ -> true | Obligation _ | Correlation _ -> false)
        and obligations =
          about (function Finding.Obligation _ -> true | Rule _ | Correlation _ -> false)
        and correlations =
          about (function Finding.Correlation _ -> true | Rule _ | Obligation _ -> false)
        in
        let optional name = function
          | [] -> []
          | es -> [ (name, `List (List.map evidence_json es)) ]
        in
        let rule_json (e : Finding.evidence) =
          match e.subject with
          | Rule id -> evidence_json ?assumes:(List.assoc_opt id assumes) e
          | Obligation _ | Correlation _ -> evidence_json e
        in
        (("evidence", `List (List.map rule_json rules)) :: optional "obligations" obligations)
        @ optional "correlations" correlations)
