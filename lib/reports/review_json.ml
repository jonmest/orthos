open Ears.Ast
module Finding = Ears.Finding
open Review_model
open Review_summary

let version = 1

let example_json (ex : Smt.Example.t) : Yojson.Safe.t =
  let origin, steps =
    match ex.origin with
    | Reached k -> ("reached", `Int k)
    | Satisfies_invariants -> ("satisfies-invariants", `Null)
  in
  `Assoc
    [
      ("origin", `String origin);
      ("steps_from_initial", steps);
      ("pre", Ears.Report.witness_json ex.pre);
      ("step", Ears.Report.step_json ~before:ex.pre ex.step);
      ("post", Ears.Report.witness_json ex.step.state);
    ]

let outcome_json = function
  | Transition { target; _ } ->
      let kind, target =
        match target with Goto state -> ("transition", `String state) | Stay -> ("stay", `Null)
      in
      [ ("outcome", `String kind); ("to", target); ("reason", `Null) ]
  | Reject reason -> [ ("outcome", `String "reject"); ("to", `Null); ("reason", `String reason) ]
  | Ignore reason -> [ ("outcome", `String "ignore"); ("to", `Null); ("reason", `String reason) ]

let rule_json t (e : entry) : Yojson.Safe.t =
  let kind, specific =
    match e.rule.kind with
    | Ubiquitous _ -> ("invariant", [])
    | StateDriven { state; _ } -> ("state-invariant", [ ("state", `String state) ])
    | StateForbidEmit { state; commands; _ } ->
        ("forbid-emit", [ ("state", `String state); ("commands", Json_util.string_list commands) ])
    | Temporal pattern -> (
        let occurrences os =
          `List
            (List.map
               (fun o ->
                 let kind =
                   match o with Enters _ -> "enter" | Accepts _ -> "accept" | Emits _ -> "emit"
                 in
                 `Assoc [ (kind, `String (occurrence_name o)) ])
               os)
        in
        ( "temporal",
          match pattern with
          | Absence { after; never; until } ->
              [
                ("pattern", `String "absence");
                ("after", occurrences after);
                ("never", occurrences never);
                ("until", occurrences until);
              ]
          | Precedence { occurs; only_after } ->
              [
                ("pattern", `String "precedence");
                ("occurs", occurrences occurs);
                ("only_after", occurrences only_after);
              ] ))
    | EventDriven { event; guard; outcome; _ } ->
        ( "event",
          ("event", `String event)
          :: ("from", Json_util.string_list (guard_states t.spec guard))
          :: outcome_json outcome )
  in
  let example =
    match e.example with
    | Some (Example ex) -> example_json ex
    | Some (Not_computed | Cannot_fire) | None -> `Null
  in
  let evidence =
    match e.level with
    | Some level -> Ears.Report.evidence_json { subject = Rule e.rule.id; level }
    | None -> `Null
  in
  `Assoc
    ([
       ("id", `String e.rule.id);
       ("kind", `String kind);
       ("line", `Int e.rule.line);
       ("text", `String e.text);
       ("locked", `Bool e.locked);
       ("critical", `Bool e.rule.critical);
     ]
    @ specific
    @ [
        ("evidence", evidence);
        ( "assumes",
          match e.level with
          | Some (Proved _ | Bounded _) -> Json_util.string_list (contracts_assumed t.spec e.rule)
          | Some Violated | None -> `List [] );
        ( "suggestion",
          match e.suggestion with
          | Some s ->
              `Assoc [ ("invariant", `String s.invariant); ("stateable", `Bool s.stateable) ]
          | None -> `Null );
        ("example", example);
      ])

let params_json params : Yojson.Safe.t =
  `List
    (List.map
       (fun (x, ty) -> `Assoc [ ("name", `String x); ("type", `String (string_of_ty ty)) ])
       params)

let definition_json p : Yojson.Safe.t =
  `Assoc
    [
      ("name", `String p.pred_name);
      ("params", params_json p.pred_params);
      ("body", `String (string_of_expr p.pred_body));
    ]

let handling_json (id, handling) : Yojson.Safe.t =
  let kind, target =
    match handling with
    | Grid.Moves_to state -> ("transition", `String state)
    | Stays -> ("stay", `Null)
    | Rejects -> ("reject", `Null)
    | Ignores -> ("ignore", `Null)
  in
  `Assoc [ ("rule", `String id); ("handling", `String kind); ("to", target) ]

let table_json t : Yojson.Safe.t =
  let gaps = gaps t in
  let events = List.map (fun s -> s.sig_name) t.spec.events in
  let cell state event : Yojson.Safe.t =
    `Assoc
      [
        ("state", `String state);
        ("event", `String event);
        ("rules", `List (List.map handling_json (Grid.handlers t.spec ~state ~event)));
        ("gap", `Bool (List.mem (state, event) gaps));
      ]
  in
  `Assoc
    [
      ("states", Json_util.string_list t.spec.states);
      ("events", Json_util.string_list events);
      ("terminal", Json_util.string_list (terminal_states t.spec));
      ("unreachable", Json_util.string_list (unreachable t));
      ("cells", `List (List.concat_map (fun state -> List.map (cell state) events) t.spec.states));
    ]

let impact_json (id, (impact : Lint.Fmea.impact)) : Yojson.Safe.t =
  let fields =
    match impact with
    | Breaks { path; deeper } ->
        [
          ("impact", `String "breaks");
          ("counterexample", Ears.Report.counterexample_json path);
          ("beyond_depth", `Bool deeper);
        ]
    | Holds_proved -> [ ("impact", `String "holds"); ("level", `String "proved") ]
    | Holds_bounded { depth; reason } ->
        [
          ("impact", `String "holds");
          ("level", `String "bounded");
          ("depth", `Int depth);
          ("reason", `String reason);
        ]
    | Independent -> [ ("impact", `String "independent") ]
    | Already_violated -> [ ("impact", `String "already-violated") ]
  in
  `Assoc (("rule", `String id) :: fields)

let trust_point_json (row : Lint.Fmea.row) : Yojson.Safe.t =
  `Assoc [ ("function", `String row.fn); ("rules", `List (List.map impact_json row.impacts)) ]

let summary_json t : Yojson.Safe.t =
  let proved, bounded, violated = count_levels t Safety in
  `Assoc
    [
      ("text", `String (summary_line t));
      ("rules", `Int (List.length t.spec.rules));
      ("errors", `Int (count_severity t Finding.Error));
      ("warnings", `Int (count_severity t Finding.Warning));
      ("notes", `Int (count_severity t Finding.Note));
      ("proved", `Int (List.length proved));
      ("proved_by_spacer", `Int (List.length (List.filter (fun m -> m = Finding.Spacer) proved)));
      ("bounded", `Int (List.length bounded));
      ("violated", `Int violated);
      ("depth", `Int t.depth);
    ]

let evidence_about t sort : Yojson.Safe.t =
  `List
    (match t.evidence with
    | Some es ->
        List.filter_map
          (fun e -> if about e = sort then Some (Ears.Report.evidence_json e) else None)
          es
    | None -> [])

let configuration_json c : Yojson.Safe.t =
  `Assoc
    [
      ("name", `String c.config_name);
      ("type", `String (string_of_ty c.config_ty));
      ("where", match c.config_where with Some w -> `String (string_of_expr w) | None -> `Null);
    ]

let constant_json c : Yojson.Safe.t =
  `Assoc
    [
      ("name", `String c.const_name);
      ("type", `String (string_of_ty c.const_ty));
      ("value", `String (string_of_expr c.const_value));
    ]

let function_json (f : fn_decl) : Yojson.Safe.t =
  `Assoc
    [
      ("name", `String f.fn_name);
      ("params", params_json f.fn_params);
      ("result", `String (string_of_ty f.fn_result));
      ("requires", Json_util.string_list (List.map string_of_expr f.fn_requires));
      ("ensures", Json_util.string_list (List.map string_of_expr f.fn_ensures));
    ]

let clause_json (c : Ears.Migration_plan.clause) : Yojson.Safe.t =
  let opt f = function Some x -> f x | None -> `Null in
  `Assoc
    [
      ("id", `String c.id);
      ("implicit", `Bool c.implicit);
      ("from", `String c.source);
      ("where", opt (fun g -> `String (string_of_expr g)) c.guard);
      ("to", `String c.target);
    ]

let host_assumption_json ((c : Ears.Migration_plan.clause), f, p) : Yojson.Safe.t =
  `Assoc [ ("clause", `String c.id); ("field", `String f); ("ensures", `String (string_of_expr p)) ]

let migration_evidence_json (e : Migrate.evidence) : Yojson.Safe.t =
  let about =
    match e.subject with
    | Totality s -> [ ("check", `String "totality"); ("state", `String s) ]
    | Preservation { state; clause; rule } ->
        [
          ("check", `String "preservation");
          ("state", `String state);
          ("clause", `String clause);
          ("rule", `String rule);
        ]
    | Continuation subj -> [ ("check", `String "continuation"); Ears.Report.subject_json subj ]
  in
  `Assoc (about @ Ears.Report.level_json e.level)

let migration_json ~file : migration_info option -> Yojson.Safe.t = function
  | None -> `Null
  | Some { plan; findings; checked } ->
      `Assoc
        [
          ("name", `String plan.name);
          ("from_version", `Int plan.old_spec.version);
          ("to_version", `Int plan.new_spec.version);
          ("clauses", `List (List.map clause_json plan.clauses));
          ( "host_assumptions",
            `List (List.map host_assumption_json (Ears.Migration_plan.host_values plan)) );
          ( "evidence",
            match checked with
            | None -> `Null
            | Some c -> `List (List.map migration_evidence_json c.evidence) );
          ( "findings",
            `List (List.map (fun finding -> Ears.Report.finding_json { file; finding }) findings) );
        ]

let to_json ~file t : Yojson.Safe.t =
  `Assoc
    [
      ("version", `Int version);
      ("command", `String "review");
      ("file", `String file);
      ("domain", `String t.spec.domain);
      ("entity", `String t.spec.entity_name);
      ("ok", `Bool (count_severity t Finding.Error = 0));
      ("examples", `Bool (t.evidence <> None));
      ("summary", summary_json t);
      ( "findings",
        `List (List.map (fun finding -> Ears.Report.finding_json { file; finding }) t.findings) );
      ("obligations", evidence_about t Obligations);
      ("correlations", evidence_about t Correlations);
      ("configuration", `List (List.map configuration_json t.spec.configs));
      ("constants", `List (List.map constant_json t.spec.consts));
      ("definitions", `List (List.map definition_json t.spec.predicates));
      ("functions", `List (List.map function_json t.spec.fns));
      ("trust_points", `List (List.map trust_point_json t.trust_points));
      ("rules", `List (List.map (rule_json t) t.entries));
      ("table", table_json t);
      ("diagram", `String (Doc.state_diagram t.spec));
      ("migration", migration_json ~file t.migration);
    ]
