open Ears.Ast
module D = Diff
module F = Ears.Finding

let version = 1
let code s = "`" ^ s ^ "`"
let plural n word = Printf.sprintf "%d %s%s" n word (if n = 1 then "" else "s")

(* --- Spec fragments as text --- *)

let target_text = function Goto s -> "transition to " ^ s | Stay -> "stay"

let commands_text = function
  | [] -> "nothing"
  | cs -> String.concat ", " (List.map Pretty.pretty_cmd cs)

let outcome_text = function
  | Transition { target; updates; commands } ->
      String.concat ", "
        (target_text target
         :: List.map (fun (f, e) -> Printf.sprintf "set %s = %s" f (string_of_expr e)) updates
        @ if commands = [] then [] else [ "emit " ^ commands_text commands ])
  | Reject reason -> Printf.sprintf "reject (%S)" reason
  | Ignore reason -> Printf.sprintf "ignore (%S)" reason

let guard_text = function Some g -> string_of_expr g | None -> "always"

(* A rule on one line, close to how it is written *)
let rule_text (r : rule) =
  match r.kind with
  | Ubiquitous { predicate; _ } -> string_of_expr predicate
  | StateDriven { state; predicate; _ } ->
      Printf.sprintf "while in %s: %s" state (string_of_expr predicate)
  | StateForbidEmit { state; commands; _ } ->
      Printf.sprintf "while in %s: never emit %s" state (String.concat ", " commands)
  | Temporal pattern -> string_of_pattern pattern
  | EventDriven { event; guard; outcome; _ } ->
      Printf.sprintf "when %s, if %s: %s" event (guard_text guard) (outcome_text outcome)

let witness_text w = code (F.string_of_witness w)

let handling_text (h : D.handling) rule =
  let what =
    match h with
    | Moves_to s -> "→ " ^ s
    | Rejected -> "reject"
    | Ignored -> "ignore"
    | Unhandled -> "unhandled"
  in
  match rule with Some id -> Printf.sprintf "%s (%s)" what id | None -> what

let item_text : D.item -> string = function
  | Domain -> "domain"
  | Entity -> "entity"
  | State -> "state"
  | Event -> "event"
  | Command -> "command"
  | Field -> "field"
  | Enum -> "enum"
  | Terminal -> "terminal"
  | Import -> "import"
  | Const -> "const"
  | Config -> "config"
  | Definition -> "define"
  | Type -> "type"
  | Function -> "pure fn"

let range_line (r : D.range_change) =
  let meaning =
    match (r.slot, r.shift) with
    | (Param _ | Configured _), Narrowed ->
        "accepts less: a strengthening of what the system accepts"
    | (Param _ | Configured _), Widened ->
        "accepts more: lint checks the rules over the wider range"
    | (Param _ | Configured _), Moved -> "accepts other values: some it accepted are now refused"
    | Stored _, Narrowed ->
        "narrowed: stored values may not fit, so a migration must map them into the range \
         (migration-range-violation)"
    | Stored _, (Widened | Moved) ->
        "WEAKENS the proofs that assumed its bounds of every stored value"
  in
  Printf.sprintf "- %s: %s → %s, %s" (D.slot_name r.slot) (code r.before) (code r.after) meaning

let shift_text : D.range_shift -> string = function
  | Narrowed -> "narrowed"
  | Widened -> "widened"
  | Moved -> "moved"

let level_text : F.level option -> string = function
  | Some (Proved _) -> "proved"
  | Some (Bounded 0) -> "checked one step"
  | Some (Bounded k) -> Printf.sprintf "model-checked to depth %d" k
  | Some Violated -> "violated"
  | None -> "—"

(* --- Counts --- *)

let matched_rules (t : D.t) =
  List.filter_map
    (function D.Rule_matched m -> Some m | Rule_added _ | Rule_removed _ -> None)
    t.rules

let changed_rules t = List.filter (fun m -> not (D.unchanged m)) (matched_rules t)

let added_rules (t : D.t) =
  List.filter_map
    (function D.Rule_added r -> Some r | Rule_matched _ | Rule_removed _ -> None)
    t.rules

let removed_rules (t : D.t) =
  List.filter_map
    (function D.Rule_removed r -> Some r | Rule_matched _ | Rule_added _ -> None)
    t.rules

let strengthened (t : D.t) =
  List.sort_uniq compare
    (List.filter_map
       (fun (c : D.safety_change) ->
         match c.verdict with Strengthened _ -> Some c.id | Weakened _ | Restated -> None)
       t.safety)

let summary_parts (t : D.t) =
  (* "2 rules changed" *)
  let count n noun participle = if n = 0 then [] else [ plural n noun ^ participle ] in
  let weak_clauses = List.filter (fun (c : D.contract_change) -> c.weakens) t.contracts in
  let weakened =
    List.filter
      (fun id -> not (List.exists (fun c -> D.contract_clause_text c = id) weak_clauses))
      (D.weakened t)
  in
  (match (weakened, weak_clauses) with
    | [], [] -> [ "no safety rule weakened" ]
    | [], _ :: _ -> []
    | _ :: _, _ ->
        [
          Printf.sprintf "WEAKENS %s: %s"
            (plural (List.length weakened) "safety rule")
            (String.concat ", " weakened);
        ])
  @ (match weak_clauses with
    | [] -> []
    | _ :: _ ->
        [
          Printf.sprintf "WEAKENS %s: %s"
            (plural (List.length weak_clauses) "contract clause")
            (String.concat ", " (List.map D.contract_clause_text weak_clauses));
        ])
  @ count (List.length (strengthened t)) "safety rule" " strengthened"
  @ count
      (List.length (List.filter (fun (c : D.contract_change) -> not c.weakens) t.contracts))
      "contract clause" " asking more of implementations"
  @ count (List.length (changed_rules t)) "rule" " changed"
  @ count (List.length (added_rules t)) "rule" " added"
  @ count (List.length (removed_rules t)) "rule" " removed"
  @ count (List.length t.cells) "behaviour change" ""
  @ count (List.length t.interface) "interface change" ""
  @ count (List.length t.ranges) "range change" ""
  @ count (List.length t.lost_guarantees) "guarantee" " lost"

(* --- Markdown --- *)

let section title lines = if lines = [] then [] else [ ("## " ^ title) :: "" :: lines ]

let safety_lines (t : D.t) =
  let entry (c : D.safety_change) =
    let texts =
      (match c.before with Some r -> [ "  - was: " ^ code (rule_text r) ] | None -> [])
      @ match c.after with Some r -> [ "  - now: " ^ code (rule_text r) ] | None -> []
    in
    let example w = if w = [] then "" else ", e.g. " ^ witness_text w in
    let head =
      match c.verdict with
      | Weakened { allowed; witness } ->
          let what =
            match (c.after, allowed) with
            | None, Some a -> "removed: now allowed: " ^ code a
            | None, None -> "removed"
            | Some _, Some a -> "now allowed: " ^ code a
            | Some _, None -> "the new spec allows a state it forbade"
          in
          let example =
            if witness = [] && c.after = None then " (no rule makes it yet)" else example witness
          in
          Printf.sprintf "- ⚠ **this change WEAKENS %s**: %s%s" c.id what example
      | Strengthened { forbidden; witness } ->
          let what =
            match (c.before, forbidden) with
            | None, Some f -> "added: now forbidden: " ^ code f
            | None, None -> "added"
            | Some _, Some f -> "now forbidden: " ^ code f
            | Some _, None -> "forbids states the old spec allowed"
          in
          Printf.sprintf "- **%s strengthened**: %s%s" c.id what (example witness)
      | Restated ->
          let what =
            match (c.before, c.after) with
            | Some _, Some _ -> "rewritten; forbids exactly what it did"
            | Some _, None -> "removed; the new spec's other rules still forbid what it did"
            | None, Some _ -> "added; the old spec's rules already forbade what it does"
            | None, None -> "unchanged"
          in
          Printf.sprintf "- **%s**: %s" c.id what
    in
    head :: texts
  in
  let weakened, rest =
    List.partition
      (fun (c : D.safety_change) ->
        match c.verdict with Weakened _ -> true | Strengthened _ | Restated -> false)
      t.safety
  in
  List.concat_map entry (weakened @ rest)

(* Weakening clauses first *)
let contract_lines (t : D.t) =
  let entry (c : D.contract_change) =
    let clause = code (string_of_expr c.clause) in
    let what =
      match (c.kind, c.weakens) with
      | Ensures, true -> Printf.sprintf "no longer ensures %s: callers lose the guarantee" clause
      | Requires, true ->
          Printf.sprintf "now requires %s: calls the old contract allowed break it" clause
      | Ensures, false -> Printf.sprintf "now ensures %s: implementations must guarantee it" clause
      | Requires, false ->
          Printf.sprintf "no longer requires %s: implementations must accept such arguments" clause
    in
    if c.weakens then
      Printf.sprintf "- ⚠ **this change WEAKENS %s**: %s, e.g. %s" c.fn what
        (witness_text c.witness)
    else Printf.sprintf "- **%s**: %s, e.g. %s" c.fn what (witness_text c.witness)
  in
  let weakening, rest = List.partition (fun (c : D.contract_change) -> c.weakens) t.contracts in
  List.map entry (weakening @ rest)

let evidence_lines (t : D.t) =
  if t.evidence = [] then []
  else
    [ "| Rule | Before | After |"; "| --- | --- | --- |" ]
    @ List.map
        (fun (e : D.evidence_change) ->
          let after = level_text e.after in
          let after =
            match (e.before, e.after) with
            | Some (Proved _ | Bounded _), Some Violated -> "**" ^ after ^ "** ⚠"
            | (None | Some Violated), _
            | Some (Proved _ | Bounded _), (None | Some (Proved _ | Bounded _)) ->
                after
          in
          Printf.sprintf "| %s | %s | %s |"
            (code (Ears.Finding.subject_name e.subject))
            (level_text e.before) after)
        t.evidence

(* "initial states wider: newly a valid initial state, e.g. `n = 1`" *)
let comparison_lines ~what ?detail ~gained ~lost (c : D.comparison) =
  let example label w = Printf.sprintf "%s, e.g. %s" label (witness_text w) in
  let line verdict examples =
    [
      Printf.sprintf "%s %s: %s%s" what verdict
        (match detail with Some d -> d ^ "; " | None -> "")
        examples;
    ]
  in
  match c with
  | Same -> []
  | Wider w -> line "wider" (example gained w)
  | Narrower w -> line "narrower" (example lost w)
  | Different { admitted; excluded } ->
      line "different" (example gained admitted ^ "; " ^ example lost excluded)

let interface_lines (t : D.t) =
  List.map
    (fun (c : D.interface_change) ->
      match c.delta with
      | Added text -> Printf.sprintf "- %s %s added" (item_text c.item) (code text)
      | Removed text -> Printf.sprintf "- %s %s removed" (item_text c.item) (code text)
      | Changed { before; after } ->
          Printf.sprintf "- %s %s: %s → %s" (item_text c.item) (code c.name) (code before)
            (code after))
    t.interface
  @ List.map
      (fun l -> "- " ^ l)
      (comparison_lines ~what:"initial states" ~gained:"newly a valid initial state"
         ~lost:"no longer a valid initial state" t.initial)

let effect_line (e : D.effect_change) =
  match e with
  | Event_changed { before; after } -> Printf.sprintf "event: %s → %s" (code before) (code after)
  | Outcome_changed { before; after } ->
      Printf.sprintf "outcome: %s → %s" (code (outcome_text before)) (code (outcome_text after))
  | Target_changed { before; after } ->
      Printf.sprintf "target: %s → %s" (code (target_text before)) (code (target_text after))
  | Update_changed { field; before; after } ->
      let set = function
        | Some e -> code (Printf.sprintf "set %s = %s" field (string_of_expr e))
        | None -> "not set"
      in
      Printf.sprintf "%s: %s → %s" (code field) (set before) (set after)
  | Emits_changed { before; after } ->
      Printf.sprintf "emits: %s → %s" (code (commands_text before)) (code (commands_text after))

let rule_name (m : D.matched) =
  if m.by_signature then
    Printf.sprintf "%s → %s (matched by event and source states)" m.old_rule.id m.new_rule.id
  else m.old_rule.id

let guard_of (r : rule) =
  match r.kind with
  | EventDriven { guard; _ } -> guard
  | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None

let rules_lines (t : D.t) =
  let changed =
    List.concat_map
      (fun (m : D.matched) ->
        let guard =
          match m.guard with
          | Some c ->
              let detail =
                Printf.sprintf "%s → %s"
                  (code (guard_text (guard_of m.old_rule)))
                  (code (guard_text (guard_of m.new_rule)))
              in
              comparison_lines ~what:"guard" ~detail ~gained:"newly admitted input"
                ~lost:"newly excluded input" c
          | None -> []
        in
        Printf.sprintf "- **%s** changed" (rule_name m)
        :: List.map (fun l -> "  - " ^ l) (guard @ List.map effect_line m.effects))
      (changed_rules t)
  in
  let added =
    List.map
      (fun r -> Printf.sprintf "- **%s** added: %s" r.id (code (rule_text r)))
      (added_rules t)
  in
  let removed =
    List.map
      (fun r -> Printf.sprintf "- **%s** removed: %s" r.id (code (rule_text r)))
      (removed_rules t)
  in
  let same =
    List.filter_map
      (fun (m : D.matched) ->
        if D.unchanged m && (m.by_signature || m.old_rule.kind <> m.new_rule.kind) then
          Some (Printf.sprintf "- **%s** rewritten, same behaviour" (rule_name m))
        else None)
      (matched_rules t)
  in
  changed @ added @ removed @ same

let cells_lines (t : D.t) =
  if t.cells = [] then []
  else
    [ "| State | Event | Before | After | e.g. |"; "| --- | --- | --- | --- | --- |" ]
    @ List.map
        (fun (c : D.cell_change) ->
          Printf.sprintf "| %s | %s | %s | %s | %s |" c.state (code c.event)
            (handling_text c.before c.before_rule)
            (handling_text c.after c.after_rule)
            (if c.witness = [] then "—" else witness_text c.witness))
        t.cells

let reachability_lines (t : D.t) =
  List.map
    (function
      | D.Newly_reachable { state; path } ->
          Printf.sprintf "- %s newly reachable: %s" (code state) (code (Review.path_text path))
      | Newly_unreachable { state; path } ->
          Printf.sprintf "- %s no longer reachable within %s (was: %s)" (code state)
            (plural t.depth "step")
            (code (Review.path_text path)))
    t.reachability

type migration_info = {
  plan : Ears.Migration_plan.t;
  findings : Ears.Finding.finding list;
  checked : Migrate.result option;
}

let in_flight_lines ~(migration : migration_info option) (t : D.t) =
  let finding_line (f : F.finding) =
    let sev = match f.severity with F.Error -> "error" | Warning -> "warning" | Note -> "note" in
    let path =
      match f.counterexample with
      | Some ce -> Printf.sprintf " (e.g. %s)" (code (Review.path_text ce))
      | None -> ""
    in
    Printf.sprintf "- **%s** (`%s`): %s%s" sev (F.string_of_kind f.kind) f.message path
  in
  match migration with
  | None ->
      if t.unmapped_states = [] then []
      else
        List.map finding_line t.unmapped_states
        @ [ ""; "Run `orthos diff --emit-migration <file.migrate>` to draft a migration file." ]
  | Some { plan; findings; checked } ->
      let header =
        [
          Printf.sprintf "Migration %s v%d → v%d (%d clause%s)." plan.name plan.old_spec.version
            plan.new_spec.version (List.length plan.clauses)
            (if List.length plan.clauses = 1 then "" else "s");
        ]
      in
      let clause_lines =
        List.map
          (fun (c : Ears.Migration_plan.clause) ->
            let guard = match c.guard with Some g -> " where " ^ string_of_expr g | None -> "" in
            let kind = if c.implicit then " (implicit)" else "" in
            Printf.sprintf "- **%s**: `%s%s -> %s`%s" c.id c.source guard c.target kind)
          plan.clauses
      in
      let host_lines =
        match Ears.Migration_plan.host_values plan with
        | [] -> []
        | hs ->
            "" :: "**Host assumptions (trust points):**"
            :: List.map
                 (fun ((c : Ears.Migration_plan.clause), f, p) ->
                   Printf.sprintf "- **%s** `%s`: `host ensures %s`" c.id f (string_of_expr p))
                 hs
      in
      let evidence_lines =
        match checked with
        | None -> []
        | Some c when c.evidence = [] -> []
        | Some c ->
            let label (e : Migrate.evidence) =
              match e.subject with
              | Totality s -> Printf.sprintf "%s mapped" s
              | Preservation { clause; rule; _ } -> Printf.sprintf "%s keeps %s" clause rule
              | Continuation subj -> Printf.sprintf "continuation keeps %s" (F.subject_name subj)
            in
            "" :: "**Evidence:**"
            :: List.map
                 (fun (e : Migrate.evidence) ->
                   Printf.sprintf "- %s — %s" (label e) (F.string_of_level e.level))
                 c.evidence
      in
      let finding_lines =
        match findings with
        | [] -> [ ""; "No migration findings." ]
        | fs -> "" :: "**Findings:**" :: List.map finding_line fs
      in
      header @ clause_lines @ host_lines @ evidence_lines @ finding_lines

let lost_guarantee_lines (t : D.t) =
  List.map
    (fun (f : F.finding) ->
      let path =
        match f.counterexample with
        | Some { steps = []; initial; _ } ->
            Printf.sprintf " (already in the initial state %s)" (code (F.string_of_witness initial))
        | Some ce -> Printf.sprintf " (e.g. %s)" (code (Review.path_text ce))
        | None -> ""
      in
      Printf.sprintf "- **warning** (`%s`): %s%s" (F.string_of_kind f.kind) f.message path)
    t.lost_guarantees

let to_markdown ?migration ~old_file ~new_file (t : D.t) =
  let header =
    [
      Printf.sprintf "# %s — spec diff" t.new_spec.domain;
      "";
      Printf.sprintf "%s → %s" (code old_file) (code new_file);
      "";
      "**" ^ String.concat " · " (summary_parts t) ^ "**";
      "";
      "Behaviour is compared with Z3 over the states both versions consider valid; each change \
       comes with a concrete witness.";
    ]
  in
  let gave_up =
    section "Not decided"
      (List.map (fun what -> "- Z3 gave up on " ^ what ^ "; reported as unchanged") t.gave_up)
  in
  (header :: section "Safety" (safety_lines t))
  @ section "Contracts" (contract_lines t)
  @ section "Evidence" (evidence_lines t)
  @ section "Lost guarantees" (lost_guarantee_lines t)
  @ section "In-flight entities" (in_flight_lines ~migration t)
  @ section "Interface" (interface_lines t)
  @ section "Ranges" (List.map range_line t.ranges)
  @ section "Rules" (rules_lines t)
  @ section "Behaviour by state and event" (cells_lines t)
  @ section
      (Printf.sprintf "Reachability (within %s)" (plural t.depth "step"))
      (reachability_lines t)
  @ gave_up
  |> List.map (String.concat "\n")
  |> String.concat "\n\n"
  |> fun doc -> doc ^ "\n"

(* --- JSON --- *)

let opt f = function Some x -> f x | None -> `Null
let witness = Ears.Report.witness_json

let comparison_json (c : D.comparison) : Yojson.Safe.t =
  let shape kind admitted excluded =
    `Assoc
      [
        ("change", `String kind);
        ("admitted", opt witness admitted);
        ("excluded", opt witness excluded);
      ]
  in
  match c with
  | Same -> shape "same" None None
  | Wider w -> shape "wider" (Some w) None
  | Narrower w -> shape "narrower" None (Some w)
  | Different { admitted; excluded } -> shape "different" (Some admitted) (Some excluded)

let handling_json (h : D.handling) rule : Yojson.Safe.t =
  let kind, target =
    match h with
    | Moves_to s -> ("transition", `String s)
    | Rejected -> ("reject", `Null)
    | Ignored -> ("ignore", `Null)
    | Unhandled -> ("unhandled", `Null)
  in
  `Assoc [ ("handling", `String kind); ("to", target); ("rule", opt (fun id -> `String id) rule) ]

let effect_json (e : D.effect_change) : Yojson.Safe.t =
  let change kind fields = `Assoc (("change", `String kind) :: fields) in
  let text s = `String s in
  match e with
  | Event_changed { before; after } ->
      change "event" [ ("before", text before); ("after", text after) ]
  | Outcome_changed { before; after } ->
      change "outcome"
        [ ("before", text (outcome_text before)); ("after", text (outcome_text after)) ]
  | Target_changed { before; after } ->
      change "target" [ ("before", text (target_text before)); ("after", text (target_text after)) ]
  | Update_changed { field; before; after } ->
      change "update"
        [
          ("field", text field);
          ("before", opt (fun e -> text (string_of_expr e)) before);
          ("after", opt (fun e -> text (string_of_expr e)) after);
        ]
  | Emits_changed { before; after } ->
      let cmds cs = `List (List.map (fun c -> text (Pretty.pretty_cmd c)) cs) in
      change "emits" [ ("before", cmds before); ("after", cmds after) ]

let rule_ref (r : rule) : Yojson.Safe.t =
  `Assoc [ ("id", `String r.id); ("line", `Int r.line); ("text", `String (rule_text r)) ]

let rule_json : D.rule_change -> Yojson.Safe.t = function
  | Rule_added r -> `Assoc [ ("change", `String "added"); ("old", `Null); ("new", rule_ref r) ]
  | Rule_removed r -> `Assoc [ ("change", `String "removed"); ("old", rule_ref r); ("new", `Null) ]
  | Rule_matched m ->
      `Assoc
        [
          ("change", `String (if D.unchanged m then "unchanged" else "changed"));
          ("old", rule_ref m.old_rule);
          ("new", rule_ref m.new_rule);
          ("matched_by", `String (if m.by_signature then "signature" else "id"));
          ("guard", opt comparison_json m.guard);
          ("effects", `List (List.map effect_json m.effects));
        ]

let safety_json (c : D.safety_change) : Yojson.Safe.t =
  let verdict, description, w =
    match c.verdict with
    | Weakened { allowed; witness } -> ("weakened", allowed, Some witness)
    | Strengthened { forbidden; witness } -> ("strengthened", forbidden, Some witness)
    | Restated -> ("restated", None, None)
  in
  `Assoc
    [
      ("rule", `String c.id);
      ("verdict", `String verdict);
      ("before", opt (fun r -> `String (rule_text r)) c.before);
      ("after", opt (fun r -> `String (rule_text r)) c.after);
      ("description", opt (fun s -> `String s) description);
      ("witness", opt witness w);
    ]

(* As in the lint report's evidence *)
let level_json subject = opt (fun level -> Ears.Report.evidence_json { subject; level })

let finding_json ~file (f : F.finding) : Yojson.Safe.t =
  Ears.Report.finding_json { Ears.Report.file; finding = f }

let in_flight_json ~old_file ~new_file ~(migration : migration_info option) (t : D.t) :
    Yojson.Safe.t =
  match migration with
  | None ->
      `Assoc
        [
          ("migration", `Null);
          ("unmapped_states", `List (List.map (finding_json ~file:old_file) t.unmapped_states));
        ]
  | Some { plan; findings; checked } ->
      let clauses =
        List.map
          (fun (c : Ears.Migration_plan.clause) ->
            `Assoc
              [
                ("id", `String c.id);
                ("implicit", `Bool c.implicit);
                ("from", `String c.source);
                ("where", opt (fun g -> `String (string_of_expr g)) c.guard);
                ("to", `String c.target);
              ])
          plan.clauses
      in
      let evidence =
        match checked with
        | None -> `Null
        | Some c ->
            `List
              (List.map
                 (fun (e : Migrate.evidence) ->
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
                     | Continuation subj ->
                         [ ("check", `String "continuation"); Ears.Report.subject_json subj ]
                   in
                   `Assoc (about @ Ears.Report.level_json e.level))
                 c.evidence)
      in
      `Assoc
        [
          ( "migration",
            `Assoc
              [
                ("name", `String plan.name);
                ("from_version", `Int plan.old_spec.version);
                ("to_version", `Int plan.new_spec.version);
                ("clauses", `List clauses);
                ("evidence", evidence);
                ("findings", `List (List.map (finding_json ~file:new_file) findings));
              ] );
          ("unmapped_states", `List []);
        ]

let interface_change_json (c : D.interface_change) : Yojson.Safe.t =
  let change, before, after =
    match c.delta with
    | Added a -> ("added", `Null, `String a)
    | Removed b -> ("removed", `String b, `Null)
    | Changed { before; after } -> ("changed", `String before, `String after)
  in
  `Assoc
    [
      ("item", `String (item_text c.item));
      ("name", `String c.name);
      ("change", `String change);
      ("before", before);
      ("after", after);
    ]

let range_json (r : D.range_change) : Yojson.Safe.t =
  `Assoc
    [
      ("slot", `String (D.slot_name r.slot));
      ("before", `String r.before);
      ("after", `String r.after);
      ("shift", `String (shift_text r.shift));
    ]

let cell_json (c : D.cell_change) : Yojson.Safe.t =
  `Assoc
    [
      ("state", `String c.state);
      ("event", `String c.event);
      ("before", handling_json c.before c.before_rule);
      ("after", handling_json c.after c.after_rule);
      ("witness", witness c.witness);
    ]

let contract_json (c : D.contract_change) : Yojson.Safe.t =
  `Assoc
    [
      ("fn", `String c.fn);
      ("clause", `String (string_of_expr c.clause));
      ("kind", `String (match c.kind with Requires -> "requires" | Ensures -> "ensures"));
      ("weakens", `Bool c.weakens);
      ("witness", witness c.witness);
    ]

let evidence_change_json (e : D.evidence_change) : Yojson.Safe.t =
  `Assoc
    [
      Ears.Report.subject_json e.subject;
      ("before", level_json e.subject e.before);
      ("after", level_json e.subject e.after);
    ]

let reachability_json : D.reachability_change -> Yojson.Safe.t = function
  | Newly_reachable { state; path } ->
      `Assoc
        [
          ("state", `String state);
          ("change", `String "newly-reachable");
          ("path", Ears.Report.counterexample_json path);
        ]
  | Newly_unreachable { state; path } ->
      `Assoc
        [
          ("state", `String state);
          ("change", `String "newly-unreachable");
          ("path", Ears.Report.counterexample_json path);
        ]

let to_json ?migration ~old_file ~new_file (t : D.t) : Yojson.Safe.t =
  `Assoc
    [
      ("version", `Int version);
      ("command", `String "diff");
      ("old_file", `String old_file);
      ("new_file", `String new_file);
      ("ok", `Bool (not (D.weakens t)));
      ("weakened", Json_util.string_list (D.weakened t));
      ("strengthened", Json_util.string_list (strengthened t));
      ("summary", `String (String.concat " · " (summary_parts t)));
      ("depth", `Int t.depth);
      ("interface", `List (List.map interface_change_json t.interface));
      ("ranges", `List (List.map range_json t.ranges));
      ("initial", comparison_json t.initial);
      ("rules", `List (List.map rule_json t.rules));
      ("cells", `List (List.map cell_json t.cells));
      ("safety", `List (List.map safety_json t.safety));
      ("contracts", `List (List.map contract_json t.contracts));
      ("evidence", `List (List.map evidence_change_json t.evidence));
      ("reachability", `List (List.map reachability_json t.reachability));
      ("in_flight", in_flight_json ~old_file ~new_file ~migration t);
      ("lost_guarantees", `List (List.map (finding_json ~file:new_file) t.lost_guarantees));
      ("gave_up", Json_util.string_list t.gave_up);
    ]

(* --- Draft migration file (--emit-migration) --- *)

let rec default_literal = function
  | TNamed { named_range = Some { lo = Some lo; _ }; _ } when lo > 0 -> string_of_int lo
  | TNamed { named_range = Some { hi = Some hi; _ }; _ } when hi < 0 -> string_of_int hi
  | TNamed n -> default_literal n.named_base
  | TInt -> "0"
  | TBool -> "false"
  | TString -> "\"\""
  | TEnum e -> e ^ "::TODO"
  | TState _ -> "TODO"
  | TRef a -> a ^ "::TODO"
  | TSet _ | TMap _ -> "TODO"

let draft_migration ~old_file ~new_file (old_spec : spec) (new_spec : spec) : string =
  let buf = Buffer.create 512 in
  let add fmt = Printf.bprintf buf fmt in
  add "// Draft migration generated by orthos diff --emit-migration\n";
  add "migration %s\n" new_spec.domain;
  add "  from %S\n" old_file;
  add "  to   %S\n\n" new_file;
  let kept_states = List.filter (fun s -> List.mem s new_spec.states) old_spec.states in
  let removed_states = List.filter (fun s -> not (List.mem s new_spec.states)) old_spec.states in
  if kept_states <> [] then add "// Implicit identity states: %s\n" (String.concat ", " kept_states);
  let old_fields = List.filter (fun (f, _) -> f <> state_field) old_spec.fields in
  let new_fields = List.filter (fun (f, _) -> f <> state_field) new_spec.fields in
  let carried_fields =
    List.filter_map
      (fun (f, ty) ->
        match List.assoc_opt f new_fields with Some ty' when ty = ty' -> Some f | _ -> None)
      old_fields
  in
  if carried_fields <> [] then add "// Carried fields: %s\n" (String.concat ", " carried_fields);
  add "\n";
  let next_id =
    let n = ref 0 in
    fun () ->
      incr n;
      Printf.sprintf "MIG-%02d" !n
  in
  let default_target = match new_spec.states with s :: _ -> s | [] -> "TODO_STATE" in
  List.iter
    (fun s ->
      add "[%s] %s -> %s. // TODO: choose target state and guard\n" (next_id ()) s default_target)
    removed_states;
  let dropped =
    List.filter_map
      (fun (f, ty) ->
        match List.assoc_opt f new_fields with Some ty' when ty = ty' -> None | _ -> Some f)
      old_fields
  in
  if dropped <> [] then add "[%s] drop field %s.\n" (next_id ()) (String.concat ", " dropped);
  List.iter
    (fun (f, ty) ->
      let is_carried =
        match List.assoc_opt f old_fields with Some ty' -> ty = ty' | None -> false
      in
      if (not is_carried) && not (starts_empty ty) then
        add "[%s] set %s = %s. // TODO: set initial value (%s) or use `host ensures ...`\n"
          (next_id ()) f (default_literal ty) (string_of_ty ty))
    new_fields;
  Buffer.contents buf
