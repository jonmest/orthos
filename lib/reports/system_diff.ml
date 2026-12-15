open Ears
module S = System_ast
module F = Finding
open Review_summary

type item = Component | Event | Rule | Invariant | Member
type delta = Added of string | Removed of string | Changed of { before : string; after : string }
type change = { item : item; name : string; delta : delta }

type kept =
  | Holds of F.level
  | Broken of F.counterexample
  | Unstatable of string
  | Unchecked of string

type old_invariant = { invariant : S.invariant; text : string; before : F.level option; now : kept }

type t = {
  old_file : string;
  new_file : string;
  name : string;
  load_findings : Report.located list;
  changes : change list;
  old_invariants : old_invariant list;
}

(* --- Structural changes --- *)

let read file = In_channel.with_open_bin file In_channel.input_all

(* Declarations matched by name: each one added, removed or changed *)
let compare_by ~item ~name ~text ~same olds news =
  let find x l = List.find_opt (fun y -> name y = name x) l in
  List.filter_map
    (fun o ->
      match find o news with
      | None -> Some { item; name = name o; delta = Removed (text `Old o) }
      | Some n ->
          if same o n then None
          else
            Some
              { item; name = name o; delta = Changed { before = text `Old o; after = text `New n } })
    olds
  @ List.filter_map
      (fun n ->
        match find n olds with
        | None -> Some { item; name = name n; delta = Added (text `New n) }
        | Some _ -> None)
      news

let changes ~old_lines ~new_lines (o : System.Load.t) (n : System.Load.t) =
  let lines = function `Old -> old_lines | `New -> new_lines in
  let member_hash (l : System.Load.t) alias =
    Option.map Spec_hash.hash (List.assoc_opt alias l.members)
  in
  let aliases (l : System.Load.t) =
    List.filter
      (fun a -> List.mem_assoc a l.members)
      (List.map (fun (i : Ast.import_decl) -> i.import_alias) l.system.imports)
  in
  compare_by ~item:Component
    ~name:(fun (c : S.component) -> c.name)
    ~text:(fun _ -> System_text.component)
    ~same:(fun a b -> { a with comp_line = 0 } = { b with comp_line = 0 })
    o.system.components n.system.components
  @ compare_by ~item:Member ~name:Fun.id
      ~text:(fun _ alias -> alias)
      ~same:(fun a b -> member_hash o a = member_hash n b)
      (aliases o) (aliases n)
  @ compare_by ~item:Event
      ~name:(fun (e : S.event) -> e.ev_name)
      ~text:(fun _ -> System_text.event)
      ~same:(fun a b -> { a with ev_line = 0 } = { b with ev_line = 0 })
      o.system.events n.system.events
  @ compare_by ~item:Rule
      ~name:(fun (r : S.rule) -> r.id)
      ~text:(fun side r -> System_text.rule (lines side) r)
      ~same:(fun a b -> { a with line = 0 } = { b with line = 0 })
      o.system.rules n.system.rules
  @ compare_by ~item:Invariant
      ~name:(fun (i : S.invariant) -> i.inv_id)
      ~text:(fun side i -> System_text.invariant (lines side) i)
      ~same:(fun a b -> { a with inv_line = 0 } = { b with inv_line = 0 })
      o.system.invariants n.system.invariants

(* --- The old invariants on the new system --- *)

let lint ~depth ~timeout_ms ~budget_ms checked =
  System.Lint.lint ~depth ~timeout_ms ~budget_ms checked

let level_in (r : System.Lint.result) id =
  List.find_map
    (fun (e : F.evidence) -> if F.subject_name e.subject = id then Some e.level else None)
    r.evidence

(* The new system, with the old invariants in place of its own. One that
   no longer type-checks there is left out and reported; the rest are
   linted together *)
let settle ~depth ~timeout_ms ~budget_ms ~old_system:(o : System.Load.t) (n : System.Load.t) =
  let with_invariants invariants = { n with system = { n.system with invariants } } in
  let unchecked reason = List.map (fun i -> (i, Unchecked reason)) o.system.invariants in
  match System.Check.check (with_invariants []) with
  | None, _ -> unchecked "the new system has errors"
  | Some _, _ -> (
      let _, findings = System.Check.check (with_invariants o.system.invariants) in
      let errors_of (i : S.invariant) =
        List.filter (fun (f : F.finding) -> List.mem i.inv_id f.rule_ids) (F.errors findings)
      in
      let statable = List.filter (fun i -> errors_of i = []) o.system.invariants in
      let unstatable =
        List.filter_map
          (fun i -> match errors_of i with f :: _ -> Some (i, Unstatable f.message) | [] -> None)
          o.system.invariants
      in
      match System.Check.check (with_invariants statable) with
      | None, _ -> unchecked "the old invariants do not type-check on the new system"
      | Some checked, _ ->
          let result = lint ~depth ~timeout_ms ~budget_ms checked in
          let kept (i : S.invariant) =
            match
              List.find_map
                (fun (f : F.finding) ->
                  if f.rule_ids = [ i.inv_id ] && f.severity = F.Error then f.counterexample
                  else None)
                result.findings
            with
            | Some path -> Broken path
            | None -> (
                match level_in result i.inv_id with
                | Some level -> Holds level
                | None -> Unchecked "not settled")
          in
          List.map
            (fun (i : S.invariant) ->
              match List.assoc_opt i unstatable with Some k -> (i, k) | None -> (i, kept i))
            o.system.invariants)

let old_levels ~depth ~timeout_ms ~budget_ms (o : System.Load.t) =
  match System.Check.check o with
  | Some checked, _ ->
      let result = lint ~depth ~timeout_ms ~budget_ms checked in
      fun id -> level_in result id
  | None, _ -> fun _ -> None

let build ~depth ~timeout_ms ~budget_ms ~old_file ~new_file =
  let o = System.Load.load old_file and n = System.Load.load new_file in
  let empty =
    {
      old_file;
      new_file;
      name = Filename.basename new_file;
      load_findings = o.findings @ n.findings;
      changes = [];
      old_invariants = [];
    }
  in
  match (o.loaded, n.loaded) with
  | Some o, Some n ->
      let old_lines = System_text.lines (read old_file) in
      let before = old_levels ~depth ~timeout_ms ~budget_ms o in
      {
        empty with
        name = n.system.name;
        changes = changes ~old_lines ~new_lines:(System_text.lines (read new_file)) o n;
        old_invariants =
          List.map
            (fun ((i : S.invariant), now) ->
              {
                invariant = i;
                text = System_text.invariant old_lines i;
                before = before i.inv_id;
                now;
              })
            (settle ~depth ~timeout_ms ~budget_ms ~old_system:o n);
      }
  | None, _ | _, None -> empty

let loaded t =
  not (List.exists (fun (l : Report.located) -> l.finding.severity = F.Error) t.load_findings)

(* An old invariant that held (proved, or model-checked) and that the new
   system breaks, or can no longer state *)
let weakened t =
  List.filter_map
    (fun o ->
      let held =
        match o.before with
        | Some (F.Proved _ | F.Bounded _) -> true
        | Some F.Violated | None -> false
      in
      match o.now with
      | (Broken _ | Unstatable _) when held -> Some o.invariant.inv_id
      | Broken _ | Unstatable _ | Holds _ | Unchecked _ -> None)
    t.old_invariants

(* --- Markdown --- *)

let item_name = function
  | Component -> "component"
  | Event -> "event"
  | Rule -> "rule"
  | Invariant -> "invariant"
  | Member -> "member spec"

let change_lines c =
  match c.delta with
  | Added text -> [ Printf.sprintf "- added %s **%s**: %s" (item_name c.item) c.name (code text) ]
  | Removed text ->
      [ Printf.sprintf "- removed %s **%s**: %s" (item_name c.item) c.name (code text) ]
  | Changed { before; after } -> (
      match c.item with
      | Member ->
          [
            Printf.sprintf
              "- changed %s **%s**: diff its two versions with `orthos diff` for what it does \
               differently"
              (item_name c.item) c.name;
          ]
      | Component | Event | Rule | Invariant ->
          [
            Printf.sprintf "- changed %s **%s**:" (item_name c.item) c.name;
            "  - before: " ^ code before;
            "  - after: " ^ code after;
          ])

(* A system invariant's evidence holds for any number of members *)
let system_level_text = function
  | F.Proved _ -> "proved for any number of members"
  | F.Bounded k -> Printf.sprintf "model-checked to depth %d, not proved" k
  | F.Violated -> "violated"

let kept_text = function
  | Holds level -> system_level_text level
  | Broken _ -> "broken: the new system reaches a state that breaks it"
  | Unstatable reason -> "can no longer be stated: " ^ reason
  | Unchecked reason -> "not checked: " ^ reason

let old_invariant_lines o =
  let head =
    Printf.sprintf "- **%s** %s — before: *%s*; now: *%s*" o.invariant.inv_id (code o.text)
      (match o.before with Some l -> system_level_text l | None -> "not settled")
      (kept_text o.now)
  in
  match o.now with
  | Broken path -> head :: Review_markdown.path_lines "path" path
  | Holds _ | Unstatable _ | Unchecked _ -> [ head ]

let to_markdown t =
  let weakened = weakened t in
  let header =
    [
      Printf.sprintf "# %s — system diff" t.name;
      "";
      Printf.sprintf "`%s` → `%s`" t.old_file t.new_file;
      "";
      Printf.sprintf "**%s · %s**"
        (plural (List.length t.changes) "change")
        (match weakened with
        | [] -> "no invariant weakened"
        | ids -> "weakens " ^ String.concat ", " ids);
    ]
  in
  let problems =
    match
      List.filter (fun (l : Report.located) -> l.finding.severity = F.Error) t.load_findings
    with
    | [] -> []
    | errors ->
        "## Errors" :: ""
        :: List.concat_map
             (fun (l : Report.located) ->
               Review_markdown.finding_lines
                 { l.finding with message = Filename.basename l.file ^ ": " ^ l.finding.message })
             errors
  in
  let changes =
    if not (loaded t) then []
    else
      "## Changes" :: ""
      :: (if t.changes = [] then [ "None." ] else List.concat_map change_lines t.changes)
  in
  let invariants =
    match t.old_invariants with
    | [] -> []
    | olds ->
        "## The old invariants on the new system" :: ""
        :: "Each invariant of the old system, settled on the new one: it is weakened when it held \
            and the new system breaks it, or cannot state it." :: ""
        :: List.concat_map old_invariant_lines olds
  in
  [ header; problems; changes; invariants ]
  |> List.filter (fun s -> s <> [])
  |> List.map (String.concat "\n")
  |> String.concat "\n\n"
  |> fun d -> d ^ "\n"

(* --- JSON --- *)

let version = 1

let to_json t =
  let str s = `String s in
  let delta = function
    | Added text -> [ ("change", str "added"); ("after", str text) ]
    | Removed text -> [ ("change", str "removed"); ("before", str text) ]
    | Changed { before; after } ->
        [ ("change", str "changed"); ("before", str before); ("after", str after) ]
  in
  let level = function Some l -> `Assoc (Report.level_json l) | None -> `Null in
  let now = function
    | Holds l -> [ ("now", str "holds"); ("level", level (Some l)) ]
    | Broken path -> [ ("now", str "broken"); ("counterexample", Report.counterexample_json path) ]
    | Unstatable reason -> [ ("now", str "unstatable"); ("reason", str reason) ]
    | Unchecked reason -> [ ("now", str "unchecked"); ("reason", str reason) ]
  in
  `Assoc
    [
      ("version", `Int version);
      ("old_file", str t.old_file);
      ("new_file", str t.new_file);
      ("system", str t.name);
      ("weakened", `List (List.map str (weakened t)));
      ( "changes",
        `List
          (List.map
             (fun c ->
               `Assoc ([ ("item", str (item_name c.item)); ("name", str c.name) ] @ delta c.delta))
             t.changes) );
      ( "old_invariants",
        `List
          (List.map
             (fun o ->
               `Assoc
                 ([
                    ("id", str o.invariant.inv_id); ("text", str o.text); ("before", level o.before);
                  ]
                 @ now o.now))
             t.old_invariants) );
      ("findings", `List (List.map Report.finding_json t.load_findings));
    ]
