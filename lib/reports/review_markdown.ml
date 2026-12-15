open Ears.Ast
module Finding = Ears.Finding
open Review_model
open Review_summary

let status_of witness =
  match List.assoc_opt state_field witness with Some v -> Finding.string_of_value v | None -> "?"

(* A map keyed by an enum holds a value for every key; an example shows
   the entries of the keys its event names, or else all of them *)
let shown_entries ~keys (value : Finding.value) =
  match value with
  | Map entries -> (
      match List.filter (fun (k, _) -> List.mem k keys) entries with
      | [] -> value
      | named -> Map named)
  | Int _ | Bool _ | String _ | State _ | Enum _ | Set _ | Opaque _ -> value

(* The entries of a map that the step changed, or else all of them *)
let changed_entries ~before (value : Finding.value) =
  match value with
  | Map entries -> (
      match before with
      | Some (Finding.Map old) -> (
          match List.filter (fun entry -> not (List.mem entry old)) entries with
          | [] -> value
          | changed -> Map changed)
      | Some (Int _ | Bool _ | String _ | State _ | Enum _ | Set _ | Opaque _) | None -> value)
  | Int _ | Bool _ | String _ | State _ | Enum _ | Set _ | Opaque _ -> value

(* "Funded, amount = 100 → Release(approval_code = 1) → Released
   (fee = 0); emits TransferToSeller(100)" *)
let example_text t (rule : rule) (ex : Smt.Example.t) =
  let fields = Smt.Example.reads t.spec rule.id in
  let keys =
    List.filter_map
      (fun (_, v) ->
        match v with
        | Finding.Enum _ -> Some v
        | Int _ | Bool _ | String _ | State _ | Set _ | Map _ | Opaque _ -> None)
      ex.step.params
  in
  let read =
    List.filter_map
      (fun (name, v) -> if List.mem name fields then Some (name, shown_entries ~keys v) else None)
      ex.pre
  in
  let before = status_of ex.pre :: (if read = [] then [] else [ Finding.string_of_witness read ]) in
  let changed =
    List.filter_map
      (fun (name, v) ->
        if name <> state_field && List.assoc_opt name ex.pre <> Some v then
          Some (name, changed_entries ~before:(List.assoc_opt name ex.pre) v)
        else None)
      ex.step.state
  in
  let after =
    status_of ex.step.state
    ^ if changed = [] then "" else Printf.sprintf " (%s)" (Finding.string_of_witness changed)
  in
  let emitted =
    match ex.step.commands with
    | [] -> "emits nothing"
    | cs -> "emits " ^ String.concat ", " (List.map Finding.string_of_emitted cs)
  in
  Printf.sprintf "%s → %s → %s; %s%s" (String.concat ", " before) (Finding.string_of_event ex.step)
    after emitted
    (match ex.origin with Reached _ -> "" | Satisfies_invariants -> " (satisfies invariants)")

let suggestion_text (s : Finding.suggestion) =
  if s.stateable then "suggested invariant: " ^ code s.invariant
  else "needs the invariant " ^ code s.invariant ^ ", which the spec language cannot state"

(* ", assuming refund's contract" for evidence that relies on contracts *)
let assuming t (rule : rule) =
  match contracts_assumed t.spec rule with [] -> "" | fns -> ", assuming " ^ contracts_phrase fns

let entry_lines t (e : entry) =
  let head =
    Printf.sprintf "- %s**%s**%s %s"
      (if e.locked then "🔒 " else "")
      e.rule.id
      (if e.rule.critical then " *@critical*" else "")
      (code e.text)
  in
  match (e.example, e.level) with
  | Some (Example ex), _ -> [ head; "  - e.g. " ^ code (example_text t e.rule ex) ]
  | Some Cannot_fire, _ -> [ head; "  - no example: the rule can never fire" ]
  | Some Not_computed, _ | None, None -> [ head ]
  | None, Some level ->
      Printf.sprintf "%s — *%s%s*" head (level_text level)
        (match level with Violated -> "" | Proved _ | Bounded _ -> assuming t e.rule)
      :: (match e.suggestion with Some s -> [ "  - " ^ suggestion_text s ] | None -> [])

(* "Created → Fund(deposit_amount = 100) [ESC-11] → Funded → ..." *)
let path_text (c : Finding.counterexample) =
  status_of c.initial
  ^ String.concat ""
      (List.map
         (fun (step : Finding.step) ->
           Printf.sprintf " → %s [%s] → %s" (Finding.string_of_event step)
             (Finding.string_of_step_outcome step.outcome)
             (status_of step.state))
         c.steps)

(* A path as a delta trace, nested under a finding: the initial state in
   full, then per step the event, the rule that handled it and only what
   changed:
     - path from `status = Open, balance = 0`:
       1. `Deposit(amount = 1)` [W-03]: `balance: 0 -> 1`; emits `Credit(1)`
       2. `Close` [unhandled: no rule matches]: (no state change) *)
let path_lines label (c : Finding.counterexample) =
  let initial =
    match c.initial with
    | [] -> ""
    | w -> " from " ^ code (Finding.string_of_witness (Finding.status_first w))
  in
  let config =
    match c.config with [] -> "" | w -> " (config " ^ code (Finding.string_of_witness w) ^ ")"
  in
  let step_line i before (step : Finding.step) =
    let calls = List.map (fun call -> "calls " ^ code (Finding.string_of_call call)) step.calls in
    let changes =
      match Finding.field_changes ~before ~after:step.state with
      | [] -> [ "(no state change)" ]
      | cs ->
          [ String.concat ", " (List.map (fun ch -> code (Finding.string_of_field_change ch)) cs) ]
    in
    let emits =
      match step.commands with
      | [] -> []
      | cs ->
          [
            "emits "
            ^ String.concat ", " (List.map (fun e -> code (Finding.string_of_emitted e)) cs);
          ]
    in
    Printf.sprintf "    %d. %s [%s]: %s" i
      (code (Finding.string_of_event step))
      (Finding.string_of_step_outcome step.outcome)
      (String.concat "; " (calls @ changes @ emits))
  in
  let steps, _ =
    List.fold_left
      (fun (lines, (i, before)) (step : Finding.step) ->
        (step_line i before step :: lines, (i + 1, step.state)))
      ([], (1, c.initial))
      c.steps
  in
  Printf.sprintf "  - %s%s%s:" label initial config :: List.rev steps

let finding_lines (f : Finding.finding) =
  let ids =
    match f.rule_ids with [] -> "" | ids -> " " ^ String.concat ", " (List.map code ids)
  in
  let line = match f.line with Some l -> Printf.sprintf " (line %d)" l | None -> "" in
  let head =
    Printf.sprintf "- **%s** %s%s%s: %s"
      (Finding.string_of_severity f.severity)
      (code (Finding.string_of_kind f.kind))
      ids line f.message
  in
  let witness =
    match f.witness with
    | Some (_ :: _ as w) -> [ "  - witness: " ^ code (Finding.string_of_witness w) ]
    | Some [] | None -> []
  in
  let path label : Finding.counterexample option -> string list = function
    | Some ({ steps = _ :: _; _ } as c) -> path_lines label c
    | Some { steps = []; _ } | None -> []
  in
  (head :: witness) @ path "path" f.counterexample @ path "other order" f.other_order

let findings_section t =
  let of_severity severity =
    List.filter (fun (f : Finding.finding) -> f.severity = severity) t.findings
  in
  let problems = of_severity Finding.Error @ of_severity Finding.Warning in
  let listing =
    if problems = [] then [ "No errors or warnings." ] else List.concat_map finding_lines problems
  in
  let folded =
    match of_severity Finding.Note with
    | [] -> []
    | notes ->
        [
          "";
          "<details>";
          Printf.sprintf "<summary>%s</summary>" (plural (List.length notes) "note");
          "";
        ]
        @ List.concat_map finding_lines notes
        @ [ ""; "</details>" ]
  in
  ("## Findings" :: "" :: listing) @ folded

(* The configuration values the proofs hold for every allowed value of,
   then the constants and named predicates the rules read (a shared one
   under its qualified name) *)
let definitions_section t =
  let spec = t.spec in
  let configs =
    List.map
      (fun c ->
        Printf.sprintf "- config **%s**: %s%s" c.config_name (string_of_ty c.config_ty)
          (match c.config_where with
          | Some w -> ", for every value with " ^ code (string_of_expr w)
          | None -> ", for every value"))
      spec.configs
  in
  let consts =
    List.map
      (fun c ->
        Printf.sprintf "- const **%s**: %s = %s" c.const_name (string_of_ty c.const_ty)
          (code (string_of_expr c.const_value)))
      spec.consts
  in
  let predicates =
    List.map
      (fun p ->
        Printf.sprintf "- **%s(%s)** %s" p.pred_name
          (String.concat ", " (List.map (fun (x, ty) -> x ^ ": " ^ string_of_ty ty) p.pred_params))
          (code (string_of_expr p.pred_body)))
      spec.predicates
  in
  match configs @ consts @ predicates with [] -> [] | lines -> "## Definitions" :: "" :: lines

(* The calculations the host implements: lint takes their contracts on
   trust, and the generated core checks them at every call *)
let functions_section t =
  let relying (f : fn_decl) =
    List.filter_map
      (fun (e : entry) ->
        match e.level with
        | Some (Proved _ | Bounded _) when List.mem f.fn_name (contracts_assumed t.spec e.rule) ->
            Some e.rule.id
        | Some (Proved _ | Bounded _ | Violated) | None -> None)
      t.entries
  in
  let clauses what = function
    | [] -> []
    | es ->
        [
          Printf.sprintf "  - %s %s" what
            (code (String.concat " and " (List.map string_of_expr es)));
        ]
  in
  match t.spec.fns with
  | [] -> []
  | fns ->
      "## Pure functions (trust points)" :: ""
      :: "The host implements these calculations. The checks take each contract on trust; the \
          generated core checks it at every call and stops the step with a contract violation when \
          it does not hold."
      :: List.concat_map
           (fun (f : fn_decl) ->
             ""
             :: Printf.sprintf "- **%s(%s) -> %s**" f.fn_name
                  (String.concat ", "
                     (List.map (fun (x, ty) -> x ^ ": " ^ string_of_ty ty) f.fn_params))
                  (string_of_ty f.fn_result)
             :: clauses "requires" f.fn_requires
             @ clauses "ensures" f.fn_ensures
             @
             match relying f with
             | [] -> [ "  - no evidence relies on it" ]
             | ids -> [ "  - relied on by " ^ String.concat ", " ids ])
           fns

(* "SUB-02, SUB-07 (proved)": what still holds with the contract broken *)
let holding_text (id, (impact : Lint.Fmea.impact)) =
  match impact with
  | Independent -> Some id
  | Holds_proved -> Some (id ^ " (proved)")
  | Holds_bounded { depth; _ } -> Some (Printf.sprintf "%s (to depth %d)" id depth)
  | Breaks _ | Already_violated -> None

let breaking (row : Lint.Fmea.row) =
  List.filter_map
    (fun (id, (impact : Lint.Fmea.impact)) ->
      match impact with
      | Breaks { path; deeper } -> Some (id, path, deeper)
      | Holds_proved | Holds_bounded _ | Independent | Already_violated -> None)
    row.impacts

let last_state (c : Finding.counterexample) =
  match List.rev c.steps with step :: _ -> step.state | [] -> c.initial

(* What breaks when one host implementation breaks its contract *)
let trust_points_section t =
  match t.trust_points with
  | [] -> []
  | rows ->
      let cell = function [] -> "—" | items -> String.concat ", " items in
      let table =
        "| Contract violated | Breaks | Holds independently |" :: "| --- | --- | --- |"
        :: List.map
             (fun (row : Lint.Fmea.row) ->
               Printf.sprintf "| %s | %s | %s |" (code row.fn)
                 (cell (List.map (fun (id, _, _) -> "**" ^ id ^ "**") (breaking row)))
                 (cell (List.filter_map holding_text row.impacts)))
             rows
      in
      let witnesses =
        List.concat_map
          (fun (row : Lint.Fmea.row) ->
            List.map
              (fun (id, path, deeper) ->
                Printf.sprintf "- %s breaks **%s**%s: %s, ending in %s" (code row.fn) id
                  (if deeper then " (on a path Spacer found beyond the depth)" else "")
                  (code (path_text path))
                  (code (Finding.string_of_witness (last_state path))))
              (breaking row))
          rows
      in
      let unattributed =
        List.sort_uniq compare
          (List.concat_map
             (fun (row : Lint.Fmea.row) ->
               List.filter_map
                 (fun (id, (impact : Lint.Fmea.impact)) ->
                   match impact with
                   | Already_violated -> Some id
                   | Breaks _ | Holds_proved | Holds_bounded _ | Independent -> None)
                 row.impacts)
             rows)
      in
      let not_blamed =
        match unattributed with
        | [] -> []
        | ids ->
            [
              "";
              Printf.sprintf
                "Not attributed to any contract: %s, violated with every contract kept (see \
                 findings)."
                (String.concat ", " ids);
            ]
      in
      "## Trust-point impact" :: ""
      :: Printf.sprintf
           "What breaks if one host implementation violates its contract while every other \
            contract holds: each function's ensures is dropped in turn and the invariants and \
            forbidden emissions are re-checked (paths of up to %d steps, then an unbounded proof). \
            A rule that reads nothing the function's result flows into holds independently."
           (fmea_depth t.depth)
      :: "" :: table
      @ (match witnesses with [] -> [] | ws -> "" :: ws)
      @ not_blamed

let rules_section t =
  let heading = function None -> "All states" | Some state -> state in
  let sections =
    None :: List.map (fun s -> Some s) t.spec.states
    |> List.filter_map (fun key ->
        match List.filter (fun e -> section_of t e.rule = key) t.entries with
        | [] -> None
        | entries ->
            (* what must always hold first, then what the system does *)
            let is_event e = e.example <> None || e.level = None in
            let events, safety = List.partition is_event entries in
            Some (key, safety @ events))
  in
  let intro =
    match t.evidence with
    | None ->
        "Examples are not shown: the checks did not run to the end, so fix the errors above first."
    | Some _ ->
        "Each transition rule has one example found by the solver: the event with its params, the \
         resulting state and the commands emitted. Its start state is reached from the initial \
         state unless marked \"(satisfies invariants)\"."
  in
  "## Rules" :: "" :: intro
  :: List.concat_map
       (fun (key, entries) ->
         ""
         :: Printf.sprintf "### %s" (heading key)
         :: ""
         :: List.concat_map (entry_lines t) entries)
       sections

let table_section t =
  match Grid.markdown ~gaps:(gaps t) ~unreachable:(unreachable t) t.spec with
  | "" -> []
  | table -> [ "## State × event"; ""; String.trim table ]

let migration_section t =
  match t.migration with
  | None -> []
  | Some { plan; findings; checked } ->
      let intro =
        Printf.sprintf "Migration %s v%d → v%d (%s)." plan.name plan.old_spec.version
          plan.new_spec.version
          (plural (List.length plan.clauses) "clause")
      in
      let clauses =
        List.map
          (fun (c : Ears.Migration_plan.clause) ->
            let guard = match c.guard with Some g -> " where " ^ string_of_expr g | None -> "" in
            let implicit = if c.implicit then " (implicit)" else "" in
            Printf.sprintf "- **%s** %s%s" c.id
              (code (Printf.sprintf "%s%s -> %s" c.source guard c.target))
              implicit)
          plan.clauses
      in
      let host_lines =
        match Ears.Migration_plan.host_values plan with
        | [] -> [ ""; "Host assumptions: none." ]
        | hs ->
            "" :: "### Host assumptions (trust points)" :: ""
            :: List.map
                 (fun ((c : Ears.Migration_plan.clause), f, p) ->
                   Printf.sprintf "- **%s** %s: %s" c.id (code f)
                     (code ("host ensures " ^ string_of_expr p)))
                 hs
      in
      let ev_lines =
        match checked with
        | None -> []
        | Some c when c.evidence = [] -> []
        | Some c ->
            let label (e : Migrate.evidence) =
              match e.subject with
              | Totality s -> Printf.sprintf "%s mapped" s
              | Preservation { clause; rule; _ } -> Printf.sprintf "%s keeps %s" clause rule
              | Continuation subj ->
                  Printf.sprintf "continuation keeps %s" (Finding.subject_name subj)
            in
            "" :: "### Migration evidence" :: ""
            :: List.map
                 (fun (e : Migrate.evidence) ->
                   Printf.sprintf "- %s — *%s*" (label e) (level_text e.level))
                 c.evidence
      in
      let f_lines =
        match findings with
        | [] -> []
        | fs -> "" :: "### Migration findings" :: "" :: List.concat_map finding_lines fs
      in
      ("## Migration" :: "" :: intro :: "" :: clauses) @ host_lines @ ev_lines @ f_lines

let to_markdown t =
  let spec = t.spec in
  let imports =
    match spec.imports @ spec.uses with
    | [] -> []
    | imports ->
        [
          "";
          "Imports: "
          ^ String.concat ", "
              (List.map
                 (fun (i : import_decl) ->
                   Printf.sprintf "%s (%s)" (code i.import_alias) (code i.import_path))
                 imports);
        ]
  in
  let header =
    [ Printf.sprintf "# %s — review" spec.domain; ""; "**" ^ summary_line t ^ "**" ] @ imports
  in
  let diagram = [ "## Lifecycle"; ""; "```mermaid"; String.trim (Doc.state_diagram spec); "```" ] in
  [
    header;
    findings_section t;
    migration_section t;
    definitions_section t;
    functions_section t;
    trust_points_section t;
    rules_section t;
    table_section t;
    diagram;
  ]
  |> List.filter (fun section -> section <> [])
  |> List.map (String.concat "\n")
  |> String.concat "\n\n"
  |> fun document -> document ^ "\n"
