open Ears.Ast
module Finding = Ears.Finding
open Review_model

let plural n word = Printf.sprintf "%d %s%s" n word (if n = 1 then "" else "s")
let code s = "`" ^ s ^ "`"

let count_severity t severity =
  List.length (List.filter (fun (f : Finding.finding) -> f.severity = severity) t.findings)

(* What a piece of evidence is about *)
type about = Safety | Obligations | Correlations

let about (e : Finding.evidence) =
  match e.subject with
  | Rule _ -> Safety
  | Obligation _ -> Obligations
  | Correlation _ -> Correlations

(* How many safety rules (or obligations, or correlated commands) are
   proved, and the depths of those checked on bounded paths, and how many
   are violated *)
let count_levels t sort =
  let levels =
    match t.evidence with
    | Some es ->
        List.filter_map
          (fun (e : Finding.evidence) -> if about e = sort then Some e.level else None)
          es
    | None -> []
  in
  ( List.filter_map (function Finding.Proved m -> Some m | Bounded _ | Violated -> None) levels,
    List.filter_map (function Finding.Bounded k -> Some k | Proved _ | Violated -> None) levels,
    List.length (List.filter (fun l -> l = Finding.Violated) levels) )

let safety_count t = List.length (List.filter is_safety_rule t.spec.rules)

(* The obligations lint checks: one per resource, when the lifecycle
   ends somewhere *)
let obligation_count t =
  match terminal_states t.spec with [] -> 0 | _ :: _ -> List.length (resources t.spec)

(* "9 safety rules proved for all reachable states · 1 model-checked to
   depth 8", or the same for obligations or correlated commands *)
let levels_parts t sort =
  let proved, bounded, violated = count_levels t sort in
  let noun, declared =
    match sort with
    | Safety -> ("safety rule", safety_count t)
    | Obligations -> ("obligation", obligation_count t)
    | Correlations -> ("correlation", List.length (correlated t.spec))
  in
  let rules n = plural n noun in
  (* The noun is said once, with the first count *)
  let counted n what ~first =
    if first then Printf.sprintf "%s %s" (rules n) what else Printf.sprintf "%d %s" n what
  in
  let parts =
    (match proved with
      | [] -> []
      | methods ->
          let by_spacer = List.length (List.filter (fun m -> m = Finding.Spacer) methods) in
          [
            ( List.length methods,
              if by_spacer = 0 then "proved for all reachable states"
              else Printf.sprintf "proved for all reachable states (%d by Spacer)" by_spacer );
          ])
    @ (match bounded with
      | [] -> []
      | k :: _ ->
          [
            ( List.length bounded,
              if k > 0 then Printf.sprintf "model-checked to depth %d" k
              else "checked one step from valid states" );
          ])
    @ if violated > 0 then [ (violated, "violated") ] else []
  in
  match (t.evidence, declared) with
  | _, 0 -> []
  | None, n -> [ rules n ^ " not checked" ]
  | Some _, _ -> List.mapi (fun i (n, what) -> counted n what ~first:(i = 0)) parts

(* "2 @critical rules proved", or "1 of 2 @critical rules not proved":
   the rules lint requires a proof of *)
let critical_part t =
  let critical = List.filter (fun e -> e.rule.critical) t.entries in
  let unproved =
    List.filter
      (fun e ->
        match e.level with
        | Some (Finding.Proved _) -> false
        | Some (Bounded _ | Violated) | None -> true)
      critical
  in
  match (critical, unproved) with
  | [], _ -> []
  | _, [] -> [ plural (List.length critical) "@critical rule" ^ " proved" ]
  | _, _ ->
      [
        Printf.sprintf "%d of %s not proved" (List.length unproved)
          (plural (List.length critical) "@critical rule");
      ]

(* "53 rules · 9 safety rules proved for all reachable states · 1
   model-checked to depth 8 · 0 errors · 2 warnings" *)
let summary_line t =
  let notes = count_severity t Finding.Note in
  String.concat " · "
    ([ plural (List.length t.spec.rules) "rule" ]
    @ levels_parts t Safety @ critical_part t @ levels_parts t Obligations
    @ levels_parts t Correlations
    @ [
        plural (count_severity t Finding.Error) "error";
        plural (count_severity t Finding.Warning) "warning";
      ]
    @ if notes > 0 then [ plural notes "note" ] else [])

let level_text = function
  | Finding.Proved Inductive -> "proved for all reachable states"
  | Proved Strengthened -> "proved for all reachable states with inferred lemmas"
  | Proved Spacer -> "proved for all reachable states by Spacer"
  | Bounded 0 -> "checked one step from valid states, no path search"
  | Bounded k -> Printf.sprintf "model-checked to depth %d, no violation found" k
  | Violated -> "violated (see findings)"

(* The state a rule is listed under: the first declared state its guard
   can hold in; none for rules that fit every state *)
let section_of t (rule : rule) =
  match rule.kind with
  | Ubiquitous _ | Temporal _ -> None
  | StateDriven { state; _ } | StateForbidEmit { state; _ } -> Some state
  | EventDriven { guard; _ } ->
      let sources = guard_states t.spec guard in
      if sources = t.spec.states then None
      else List.find_opt (fun s -> List.mem s sources) t.spec.states

(* The (state, event) cells with a coverage gap, from the findings *)
let gaps t =
  List.filter_map
    (fun (f : Finding.finding) ->
      match (f.about_state, f.about_event) with
      | Some state, Some event when f.kind = CoverageGap -> Some (state, event)
      | _, _ -> None)
    t.findings
  |> List.sort_uniq compare

(* The states no path reaches *)
let unreachable t =
  List.filter_map
    (fun (f : Finding.finding) ->
      match f.about_state with
      | Some state when f.kind = UnreachableState -> Some state
      | Some _ | None -> None)
    t.findings
  |> List.sort_uniq compare
