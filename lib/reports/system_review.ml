open Ears
module S = System_ast
module F = Finding
open Review_summary

type t = {
  file : string;
  source : string;
  loaded : System.Load.t option;
  findings : Report.located list;
  evidence : F.evidence list option;
  populations : (string * string list) list;
}

let build ~depth ~timeout_ms ~budget_ms file =
  let source = In_channel.with_open_bin file In_channel.input_all in
  let outcome = System.Load.load file in
  let here = List.map (fun finding -> { Report.file; finding }) in
  let empty =
    {
      file;
      source;
      loaded = outcome.loaded;
      findings = outcome.findings;
      evidence = None;
      populations = [];
    }
  in
  match outcome.loaded with
  | None -> empty
  | Some loaded -> (
      match System.Check.check loaded with
      | None, findings -> { empty with findings = empty.findings @ here findings }
      | Some checked, findings ->
          let result = System.Lint.lint ~depth ~timeout_ms ~budget_ms checked in
          {
            empty with
            findings = empty.findings @ here (findings @ result.findings);
            evidence = Some result.evidence;
            populations = result.populations;
          })

let findings t = List.map (fun (l : Report.located) -> l.finding) t.findings
let name t = match t.loaded with Some l -> l.system.name | None -> Filename.basename t.file

(* --- Reading the system --- *)

let level t id =
  Option.bind t.evidence (fun evidence ->
      List.find_map
        (fun (e : F.evidence) -> if F.subject_name e.subject = id then Some e.level else None)
        evidence)

let populations t id = Option.value (List.assoc_opt id t.populations) ~default:[]

let level_phrase t ~two id =
  let any = String.concat " and " (populations t id) in
  match level t id with
  | Some (F.Proved _) ->
      if two then Printf.sprintf "proved for every two members, for any number of %s" any
      else Printf.sprintf "proved for any number of %s" any
  | Some (F.Bounded k) ->
      Printf.sprintf "model-checked to depth %d for any number of %s, not proved" k any
  | Some F.Violated -> "violated (see findings)"
  | None -> "not settled: the system has errors"

let spec_path (sys : S.t) alias =
  List.find_map
    (fun (i : Ast.import_decl) -> if i.import_alias = alias then Some i.import_path else None)
    sys.imports

let kind_text (c : S.component) =
  match c.kind with
  | One -> ("one", "—")
  | Many { key; parent = None } -> ("many, by " ^ Ast.string_of_ty key, "—")
  | Many { key; parent = Some p } ->
      ("many, by " ^ Ast.string_of_ty key, Printf.sprintf "%s (via %s)" (code p.parent_pop) p.via)

(* The member events a system rule sends to a component: the rest are the
   member's own *)
let sent (sys : S.t) comp =
  List.concat_map
    (fun (r : S.rule) ->
      List.filter_map
        (fun (a : S.action) ->
          match a with
          | Create { pop; then_step = Some call; _ } when pop = comp -> Some call.call_event
          | Step { target = Singleton c | Instance (c, _); call } when c = comp ->
              Some call.call_event
          | Step_every { pop; call; _ } when pop = comp -> Some call.call_event
          | Create _ | Step _ | Step_every _ -> None)
        (S.effects_of r))
    sys.rules

let own_events (loaded : System.Load.t) (c : S.component) =
  match List.assoc_opt c.spec_alias loaded.members with
  | None -> []
  | Some spec ->
      let sent = sent loaded.system c.name in
      List.filter_map
        (fun (s : Ast.signature) -> if List.mem s.sig_name sent then None else Some s.sig_name)
        spec.events

(* What a rule does to one component *)
let effect_on comp (a : S.action) =
  match a with
  | Create { pop; then_step; _ } when pop = comp -> (
      match then_step with
      | Some call -> Some ("create, " ^ call.call_event)
      | None -> Some "create")
  | Step { target = Singleton c | Instance (c, _); call } when c = comp -> Some call.call_event
  | Step_every { pop; on; call; _ } when pop = comp ->
      Some ((match on with Some _ -> "children: " | None -> "every: ") ^ call.call_event)
  | Create _ | Step _ | Step_every _ -> None

let effects (sys : S.t) event comp =
  List.sort_uniq compare
    (List.concat_map
       (fun (r : S.rule) ->
         if r.event = event then List.filter_map (effect_on comp) (S.effects_of r) else [])
       sys.rules)

let source_lines t = System_text.lines t.source
let invariant_ids (sys : S.t) = List.map (fun (i : S.invariant) -> i.inv_id) sys.invariants

(* Guarantees lint derives on its own: each parent link *)
let derived t (sys : S.t) =
  match t.evidence with
  | None -> []
  | Some evidence ->
      List.filter_map
        (fun (e : F.evidence) ->
          let id = F.subject_name e.subject in
          if List.mem id (invariant_ids sys) then None else Some id)
        evidence

let summary t =
  let fs = findings t in
  let counts =
    match t.loaded with
    | None -> []
    | Some l ->
        let sys = l.system in
        let proved =
          List.length
            (List.filter
               (fun id ->
                 match level t id with Some (F.Proved _) -> true | Some _ | None -> false)
               (invariant_ids sys))
        in
        [
          plural (List.length sys.components) "component";
          plural (List.length sys.rules) "rule";
          Printf.sprintf "%s, %d proved for any number of members"
            (plural (List.length sys.invariants) "invariant")
            proved;
        ]
  in
  String.concat " · "
    (counts
    @ [ plural (List.length (F.errors fs)) "error"; plural (List.length (F.warnings fs)) "warning" ]
    )

(* --- Markdown --- *)

let finding_lines t (l : Report.located) =
  let f = l.finding in
  let f =
    if l.file = t.file then f
    else { f with message = Printf.sprintf "in %s: %s" (Filename.basename l.file) f.message }
  in
  Review_markdown.finding_lines f

let findings_section t =
  let problems =
    List.filter (fun (l : Report.located) -> l.finding.severity <> F.Note) t.findings
  in
  let notes = List.filter (fun (l : Report.located) -> l.finding.severity = F.Note) t.findings in
  "## Findings" :: ""
  ::
  (if problems = [] then [ "No errors or warnings." ]
   else List.concat_map (finding_lines t) problems)
  @
  match notes with
  | [] -> []
  | _ ->
      [
        "";
        "<details>";
        Printf.sprintf "<summary>%s</summary>" (plural (List.length notes) "note");
        "";
      ]
      @ List.concat_map (finding_lines t) notes
      @ [ ""; "</details>" ]

let table header rows =
  let row cells = "| " ^ String.concat " | " cells ^ " |" in
  row header :: row (List.map (fun _ -> "---") header) :: List.map row rows

let components_section (loaded : System.Load.t) =
  let sys = loaded.system in
  "## Components" :: ""
  :: table
       [ "Component"; "Spec"; "Instances"; "Parent"; "Own events" ]
       (List.map
          (fun (c : S.component) ->
            let instances, parent = kind_text c in
            [
              code c.name;
              (match spec_path sys c.spec_alias with
              | Some path -> Printf.sprintf "%s (%s)" (code c.spec_alias) (code path)
              | None -> code c.spec_alias);
              instances;
              parent;
              (match own_events loaded c with
              | [] -> "—"
              | es -> String.concat ", " (List.map code es));
            ])
          sys.components)

let events_section t (sys : S.t) =
  let rules_of (e : S.event) = List.filter (fun (r : S.rule) -> r.event = e.ev_name) sys.rules in
  let event (e : S.event) =
    let head = System_text.event e in
    ("### " ^ head) :: ""
    ::
    (match rules_of e with
    | [] -> [ "No rule: the event changes nothing." ]
    | rules ->
        List.map
          (fun (r : S.rule) ->
            Printf.sprintf "- **%s** %s" r.id (code (System_text.rule (source_lines t) r)))
          rules)
  in
  "## Rules" :: ""
  :: List.concat (List.mapi (fun i e -> (if i = 0 then [] else [ "" ]) @ event e) sys.events)

let two_members (i : S.invariant) =
  match i.head with Members { other; _ } -> Option.is_some other | Whole -> false

(* The population an invariant quantifies over, or counts as a whole *)
let population_of (i : S.invariant) =
  match (i.head, S.aggregates i.predicate) with
  | Members { pop; _ }, _ -> pop
  | Whole, a :: _ -> a.agg_pop
  | Whole, [] -> ""

let invariants_section t (sys : S.t) =
  let invariants =
    List.map
      (fun (i : S.invariant) ->
        Printf.sprintf "- **%s** %s — *%s*" i.inv_id
          (code (System_text.invariant (source_lines t) i))
          (level_phrase t ~two:(two_members i) i.inv_id))
      sys.invariants
  in
  let derived =
    List.map
      (fun id ->
        Printf.sprintf "- **%s** each member names the parent it was created on — *%s*" id
          (level_phrase t ~two:false id))
      (derived t sys)
  in
  ("## Invariants" :: "" :: (if invariants = [] then [ "None declared." ] else invariants))
  @ if derived = [] then [] else "" :: "Derived by lint:" :: "" :: derived

let effects_section (sys : S.t) =
  "## Event × component" :: ""
  :: "What each system event does to each component: `create`, the member event it steps one \
      instance with, `every:` for every member, `children:` for the members of one parent." :: ""
  :: table
       ("Event" :: List.map (fun (c : S.component) -> code c.name) sys.components)
       (List.map
          (fun (e : S.event) ->
            code e.ev_name
            :: List.map
                 (fun (c : S.component) ->
                   match effects sys e.ev_name c.name with
                   | [] -> "—"
                   | es -> String.concat "<br>" es)
                 sys.components)
          sys.events)

let to_markdown t =
  let header = [ Printf.sprintf "# %s — system review" (name t); ""; "**" ^ summary t ^ "**" ] in
  let body =
    match t.loaded with
    | None -> []
    | Some loaded ->
        let sys = loaded.system in
        [
          components_section loaded;
          invariants_section t sys;
          events_section t sys;
          effects_section sys;
        ]
  in
  header :: findings_section t :: body |> List.map (String.concat "\n") |> String.concat "\n\n"
  |> fun document -> String.trim document ^ "\n"

(* --- JSON --- *)

let version = 1

let to_json t =
  let str s = `String s in
  let sys_fields =
    match t.loaded with
    | None -> []
    | Some loaded ->
        let sys = loaded.system in
        [
          ( "components",
            `List
              (List.map
                 (fun (c : S.component) ->
                   `Assoc
                     ([
                        ("name", str c.name);
                        ("spec", str c.spec_alias);
                        ("instances", str (match c.kind with One -> "one" | Many _ -> "many"));
                        ("own_events", `List (List.map str (own_events loaded c)));
                      ]
                     @
                     match S.parent_of c with
                     | Some p -> [ ("parent", str p.parent_pop); ("via", str p.via) ]
                     | None -> []))
                 sys.components) );
          ( "rules",
            `List
              (List.map
                 (fun (r : S.rule) ->
                   `Assoc
                     [
                       ("id", str r.id);
                       ("event", str r.event);
                       ("line", `Int r.line);
                       ("text", str (System_text.rule (source_lines t) r));
                     ])
                 sys.rules) );
          ( "invariants",
            `List
              (List.map
                 (fun (i : S.invariant) ->
                   `Assoc
                     [
                       ("id", str i.inv_id);
                       ("population", str (population_of i));
                       ("members", `Int (if two_members i then 2 else 1));
                       ("line", `Int i.inv_line);
                       ("text", str (System_text.invariant (source_lines t) i));
                       ( "level",
                         match level t i.inv_id with
                         | Some l -> `Assoc (Report.level_json l)
                         | None -> `Null );
                       ("for_any_number_of", `List (List.map str (populations t i.inv_id)));
                     ])
                 sys.invariants) );
        ]
  in
  `Assoc
    ([ ("version", `Int version); ("file", str t.file); ("system", str (name t)) ]
    @ sys_fields
    @ [ ("findings", `List (List.map Report.finding_json t.findings)) ])
