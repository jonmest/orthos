open Ears
module Q = Lint.Questions
module G = Lint.Guarantees
module M = Lint.Mutate
module R = Questions_report

type rule = { id : string; text : string; kills : M.result_entry list }

type t = {
  spec : Ast.spec;
  questions : Q.result;
  surprising : Q.question list;
  mutation : M.report;
  rules : rule list;
  left : M.result_entry list;
  simplification : Spec_equiv.Simplify.report;
}

(* --- Does a survivor's mutant break a rule? --- *)

let status_of (w : Finding.witness) =
  match List.assoc_opt Ast.state_field w with
  | Some (Finding.State s | Finding.Enum (_, s) | Finding.Opaque s) -> Some s
  | Some (Finding.Int _ | Finding.Bool _ | Finding.String _ | Finding.Set _ | Finding.Map _) | None
    ->
      None

(* The mutant's run of a survivor's path: the path up to its last step,
   then the mutant's step *)
let mutant_run (path : Finding.counterexample) (other : Lint.Distinguish.behaviour) =
  match List.rev path.steps with
  | [] -> path.steps
  | (last : Finding.step) :: before ->
      List.rev
        ({ last with outcome = other.outcome; commands = other.commands; state = other.state }
        :: before)

let holds_in (spec : Ast.spec) (config : Finding.witness) (state : Finding.witness) predicate =
  let env = List.map (fun (k, v) -> (k, Traces.Trace.value_of_finding v)) (config @ state) in
  match Traces.Trace_eval.eval_bool ~states:spec.states ~env predicate with
  | Ok b -> b
  | Error _ -> true

let occurs ~(pre : Finding.witness) (step : Finding.step) = function
  | Ast.Enters s -> status_of step.state = Some s && status_of pre <> Some s
  | Ast.Accepts e -> (
      step.event = e
      &&
      match step.outcome with
      | Transitioned _ -> true
      | Rejected _ | Ignored _ | Unhandled -> false)
  | Ast.Emits c -> List.exists (fun (e : Finding.emitted) -> e.command = c) step.commands

(* Some step breaks the absence: it does one of [never] while the scope
   is open (opened by a step after one doing [after], or by the initial
   state entering its state) and does none of [until] *)
let breaks_absence (path : Finding.counterexample) steps ~after ~never ~until =
  let any pre step = List.exists (occurs ~pre step) in
  let starts =
    List.exists
      (function Ast.Enters s -> status_of path.initial = Some s | Accepts _ | Emits _ -> false)
      after
  in
  let rec go pre open_ = function
    | [] -> false
    | (step : Finding.step) :: rest ->
        (open_ && any pre step never && not (any pre step until))
        ||
        let open_ = (open_ && not (any pre step until)) || any pre step after in
        go step.state open_ rest
  in
  go path.initial starts steps

let kills (spec : Ast.spec) (rule : Ast.rule) (e : M.result_entry) =
  match e.status with
  | Killed _ | Equivalent _ | Unsettled _ -> false
  | Survived { path; other } -> (
      let run = mutant_run path other in
      let final = other.state in
      match rule.kind with
      | Ubiquitous { predicate; _ } -> not (holds_in spec path.config final predicate)
      | StateDriven { state; predicate; _ } ->
          status_of final = Some state && not (holds_in spec path.config final predicate)
      | Temporal (Absence { after; never; until }) -> breaks_absence path run ~after ~never ~until
      | Temporal (Precedence _) | StateForbidEmit _ | EventDriven _ -> false)

(* --- The worklist --- *)

(* The guarantees and temporal guarantees as rules, with the IDs
   [orthos harden --only questions --all] gives them *)
let suggested spec questions =
  let shown = R.shown ~all:true spec questions in
  List.map
    (fun (g, id) -> (id, G.rule_text spec ~id g, G.as_rule spec ~id ~line:0 g))
    shown.guarantees
  @ List.map
      (fun ((g : Q.temporal_guarantee), id) ->
        ( id,
          Q.temporal_rule ~id g,
          { Ast.id; kind = Temporal g.pattern; line = 0; critical = false } ))
      shown.temporal

let survived (e : M.result_entry) =
  match e.status with Survived _ | Unsettled _ -> true | Killed _ | Equivalent _ -> false

let analyse ?(imported_specs = []) ?extra_kill ?(recorded = []) ?(marked = []) ~depth ~max_mutants
    spec =
  let questions = Q.ask ~imported_specs ~depth ~recorded ~marked spec in
  let surprising =
    List.filter
      (fun (q : Q.question) -> Q.says_yes q.answer && not (Q.settled q))
      questions.questions
  in
  let mutation = M.run ~imported_specs ~depth ~max_mutants ?extra_kill spec in
  let survivors = List.filter survived mutation.entries in
  let rules =
    List.map
      (fun (id, text, rule) -> { id; text; kills = List.filter (kills spec rule) survivors })
      (suggested spec questions)
    |> List.filter (fun r -> r.kills <> [])
    |> List.stable_sort (fun a b -> compare (List.length b.kills) (List.length a.kills))
  in
  let killed_by_some e = List.exists (fun r -> List.memq e r.kills) rules in
  {
    spec;
    questions;
    surprising;
    mutation;
    rules;
    left = List.filter (fun e -> not (killed_by_some e)) survivors;
    simplification = Spec_equiv.Simplify.analyze ~imported_specs spec;
  }

let score_after h =
  let counted = h.mutation.total - h.mutation.equivalent in
  (counted - List.length h.left, counted)

let pct (k, n) = if n = 0 then 100.0 else 100.0 *. float_of_int k /. float_of_int n

(* --- Text --- *)

let mutant_line (e : M.result_entry) = Printf.sprintf "[%s] %s" e.rule_id e.description

let to_text h =
  let buf = Buffer.create 1024 in
  let line fmt = Printf.kbprintf (fun b -> Buffer.add_char b '\n') buf fmt in
  let m = h.mutation in
  line "Hardening worklist for %s" h.spec.domain;
  line "  Mutation score: %d/%d killed (%.1f%%), %d survived, %d equivalent" m.killed
    (m.total - m.equivalent) (M.kill_rate m) m.survived m.equivalent;
  let after = score_after h in
  line "  With every suggested rule added: %d/%d killed (%.1f%%)" (fst after) (snd after)
    (pct after);
  if h.rules <> [] then (
    line "";
    line "Rules to add: true of the spec, stated by none of its rules, each killing survivors:";
    List.iter
      (fun r ->
        line "  %s" r.text;
        line "    kills %d: %s" (List.length r.kills)
          (String.concat "; " (List.map mutant_line r.kills)))
      h.rules);
  if h.left <> [] then (
    line "";
    line
      "Survivors no rule above kills (run `orthos harden --only mutants` for their paths; pin the \
       spec's step with --capture, or change the rule):";
    List.iter
      (fun (e : M.result_entry) ->
        match e.status with
        | Survived { path; other } ->
            let spec_does, mutant_does = M.question path other in
            line "  %s" (mutant_line e);
            line "    the spec:   %s" spec_does;
            line "    the mutant: %s" mutant_does
        | Unsettled why -> line "  %s (no difference found: %s)" (mutant_line e) why
        | Killed _ | Equivalent _ -> ())
      h.left);
  if h.surprising <> [] then (
    line "";
    line "Behaviours the spec allows (orthos harden --only questions shows the paths):";
    List.iter (fun (q : Q.question) -> line "  [%s] %s" q.key q.text) h.surprising);
  if h.simplification.suggestions <> [] then (
    line "";
    line "Proved simplifications (orthos harden --only simplify --apply-safe):";
    List.iter
      (fun (s : Spec_equiv.Simplify.suggestion) -> line "  [%s] %s" s.id s.description)
      h.simplification.suggestions);
  Buffer.contents buf

(* --- JSON --- *)

let mutant_json (e : M.result_entry) =
  `Assoc [ ("rule_id", `String e.rule_id); ("description", `String e.description) ]

let to_json h : Yojson.Safe.t =
  let m = h.mutation in
  let after = score_after h in
  `Assoc
    [
      ("domain", `String h.spec.domain);
      ("mutation_killed", `Int m.killed);
      ("mutation_total", `Int m.total);
      ("mutation_survived", `Int m.survived);
      ("mutation_equivalent", `Int m.equivalent);
      ("mutation_kill_rate_pct", `Float (M.kill_rate m));
      ("killed_with_rules", `Int (fst after));
      ("kill_rate_with_rules_pct", `Float (pct after));
      ( "rules",
        `List
          (List.map
             (fun r ->
               `Assoc
                 [
                   ("id", `String r.id);
                   ("rule", `String r.text);
                   ("kills", `List (List.map mutant_json r.kills));
                 ])
             h.rules) );
      ( "surviving_mutants",
        `List
          (List.map
             (fun (e : M.result_entry) ->
               match e.status with
               | Survived { path; other } ->
                   let spec_does, mutant_does = M.question path other in
                   `Assoc
                     [
                       ("rule_id", `String e.rule_id);
                       ("description", `String e.description);
                       ("path", Report.counterexample_json path);
                       ("spec_does", `String spec_does);
                       ("mutant_does", `String mutant_does);
                     ]
               | Unsettled _ | Killed _ | Equivalent _ -> mutant_json e)
             h.left) );
      ( "surprising_questions",
        `List
          (List.map
             (fun (q : Q.question) ->
               `Assoc [ ("key", `String q.key); ("question", `String q.text) ])
             h.surprising) );
      ("unstated_guarantees", `Int (List.length h.questions.guarantees));
      ("simplifications", Spec_equiv.Simplify.to_json h.simplification);
    ]
