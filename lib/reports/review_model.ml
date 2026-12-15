open Ears.Ast
module Finding = Ears.Finding

(* What the review has to say about a transition rule's example *)
type example =
  | Not_computed  (** lint did not run to the end *)
  | Cannot_fire  (** no state and params make the rule fire *)
  | Example of Smt.Example.t

type entry = {
  rule : rule;
  text : string;  (** the rule as written in the spec file *)
  locked : bool;  (** a human locked the rule ({!Lock}) *)
  level : Finding.level option;  (** how strongly a safety rule is established *)
  suggestion : Finding.suggestion option;
      (** the inductive invariant a Spacer proof of the rule needed *)
  example : example option;  (** for a transition rule *)
}

type migration_info = {
  plan : Ears.Migration_plan.t;
  findings : Finding.finding list;
  checked : Migrate.result option;
}

type t = {
  spec : spec;
  depth : int;
  findings : Finding.finding list;
  evidence : Finding.evidence list option;
  entries : entry list;  (** in rule order *)
  migration : migration_info option;
  trust_points : Lint.Fmea.row list;
      (** what breaks when one pure function breaks its contract; none when lint did not run to the
          end or no function declares an ensures *)
}

let starts_with prefix s =
  String.length s >= String.length prefix && String.sub s 0 (String.length prefix) = prefix

(* A rule as the author wrote it: from its ID line to the blank line or
   the next rule, on one line, without the ID *)
let source_text lines ~id ~line =
  let rec collect i acc =
    if i >= Array.length lines then List.rev acc
    else
      let line = String.trim lines.(i) in
      if line = "" || (acc <> [] && (starts_with "[" line || starts_with "//" line || line = "}"))
      then List.rev acc
      else collect (i + 1) (line :: acc)
  in
  let text = String.concat " " (collect (line - 1) []) in
  let drop prefix s =
    if starts_with prefix s then
      String.trim (String.sub s (String.length prefix) (String.length s - String.length prefix))
    else s
  in
  drop ("[" ^ id ^ "]") text

(* ... and without a spec rule's [@critical] mark, shown apart *)
let rule_text lines (rule : rule) =
  let text = source_text lines ~id:rule.id ~line:rule.line in
  if rule.critical && starts_with "@critical" text then
    String.trim (String.sub text 9 (String.length text - 9))
  else text

let transition_ids (spec : spec) =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { outcome = Transition _; _ } -> Some rule.id
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          None)
    spec.rules

(* Trust-point analysis re-checks the safety rules once per contract, so it
   searches no deeper than lint did, nor than its own default *)
let fmea_depth depth = min depth Lint.Fmea.default_depth

let build ?(imported_specs = []) ?(locked = []) ?migration ~depth ~source ~findings ~evidence
    (spec : spec) =
  let lines = Array.of_list (String.split_on_char '\n' source) in
  let examples =
    Option.map
      (fun _ ->
        let ts = Smt.Transition_system.create (Smt.Symbolic.create ~imported_specs spec) in
        Smt.Example.for_rules ts ~depth (transition_ids spec))
      evidence
  in
  let example (rule : rule) =
    match (rule.kind, examples) with
    | EventDriven { outcome = Transition _; _ }, None -> Some Not_computed
    | EventDriven { outcome = Transition _; _ }, Some found -> (
        match List.assoc_opt rule.id found with
        | Some (Some ex) -> Some (Example ex)
        | Some None | None -> Some Cannot_fire)
    | EventDriven { outcome = Reject _ | Ignore _; _ }, _
    | (Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _), _ ->
        None
  in
  let level (rule : rule) =
    Option.bind evidence
      (List.find_map (fun (e : Finding.evidence) ->
           if e.subject = Rule rule.id then Some e.level else None))
  in
  let suggestion (rule : rule) =
    List.find_map
      (fun (f : Finding.finding) -> if List.mem rule.id f.rule_ids then f.suggestion else None)
      findings
  in
  let entry rule =
    {
      rule;
      text = rule_text lines rule;
      locked = List.mem rule.id locked;
      level = level rule;
      suggestion = suggestion rule;
      example = example rule;
    }
  in
  let trust_points =
    match evidence with
    | None -> []
    | Some es ->
        let violated =
          List.filter_map
            (fun (e : Finding.evidence) ->
              match (e.subject, e.level) with
              | Rule id, Violated -> Some id
              | Rule _, (Proved _ | Bounded _) | (Obligation _ | Correlation _), _ -> None)
            es
        in
        Lint.Fmea.analyze ~imported_specs ~depth:(fmea_depth depth) ~violated spec
  in
  { spec; depth; findings; evidence; entries = List.map entry spec.rules; migration; trust_points }
