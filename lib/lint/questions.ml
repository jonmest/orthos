open Ears.Ast
open Smt
module Ts = Transition_system

type family =
  | After_state
  | Emitted_twice
  | Emitted_again_in_state
  | Reentered
  | Reaches
  | Decreases
  | Increases
  | Pattern of Patterns.kind

let string_of_family = function
  | After_state -> "after-state"
  | Emitted_twice -> "emitted-twice"
  | Emitted_again_in_state -> "emitted-again-in-state"
  | Reentered -> "reentered"
  | Reaches -> "reaches"
  | Decreases -> "decreases"
  | Increases -> "increases"
  | Pattern k -> Patterns.string_of_kind k

type answer = Yes of Ears.Finding.counterexample | No_proved | No_within of int

let string_of_answer = function Yes _ -> "yes" | No_proved | No_within _ -> "no"
let says_yes = function Yes _ -> true | No_proved | No_within _ -> false

type question = {
  key : string;
  family : family;
  text : string;
  pattern : pattern option;
  answer : answer;
  last_rule : string option;
  score : int;
  why : string list;
  recorded : bool option;
}

let settled q = q.recorded = Some (says_yes q.answer)

type decided = { d_key : string; d_text : string; by : string list; how : string }

type result = {
  questions : question list;
  decided : decided list;
  guarantees : Guarantees.t list;
  depth : int;
}

(* --- Generating --- *)

(* What a question asks before it is answered: a temporal rule to break,
   or a field to see change *)
type ask = Breaks of pattern | Changes of { field : string; down : bool }

type draft = {
  d_family : family;
  key : string;
  text : string;
  ask : ask;
  trigger : string option;
  reason : string option;  (** why a recognised pattern asks it *)
}

let absence after never until = Absence { after; never; until }

(* The spec's temporal rule that is at least as strict as the absence:
   it opens its scope on every trigger of the question, forbids every
   occurrence it asks about, and closes on no more *)
let stricter_rule (spec : spec) ~after ~never ~until =
  let subset xs ys = List.for_all (fun x -> List.mem x ys) xs in
  List.find_map
    (fun (id, p) ->
      match p with
      | Absence { after = a; never = n; until = u }
        when subset after a && subset never n && subset u until ->
          Some id
      | Absence _ | Precedence _ -> None)
    (temporal_rules spec)

(* A transition rule pinned to a state by its guard: what it does there *)
type pinned = { id : string; target : target; emits : string list }

let pinned_rules (spec : spec) state =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { guard; outcome = Transition { target; commands; _ }; _ }
        when guard_pinned_state spec guard = Some state ->
          Some { id = rule.id; target; emits = List.map (fun c -> c.cmd_name) commands }
      | EventDriven { outcome = Transition _ | Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          None)
    spec.rules

(* A draft per integer field some rule writes, for each direction; the others are decided *)
let monotone_drafts (spec : spec) ~decide =
  let written = Guarantees.written spec in
  List.concat_map
    (fun (f, ty) ->
      match erase ty with
      | TInt ->
          let draft down =
            let verb = if down then "decrease" else "increase" in
            let key = verb ^ ":" ^ f and text = Printf.sprintf "Can %s %s?" f verb in
            let counter =
              List.find_opt
                (fun d ->
                  d.role_field = f
                  && match d.role with Counter -> true | Money | At_most _ | At_least _ -> false)
                spec.field_roles
            in
            match (counter, List.mem f written) with
            | Some d, _ when down ->
                let id = field_role_id d in
                decide key text [ id ]
                  (Printf.sprintf "no: %s is a counter, and lint proves or refutes %s" f id);
                []
            | Some _, true ->
                decide key text [] (Printf.sprintf "by design: %s is a counter" f);
                []
            | None, true ->
                [
                  {
                    d_family = (if down then Decreases else Increases);
                    key;
                    text;
                    ask = Changes { field = f; down };
                    trigger = None;
                    reason = None;
                  };
                ]
            | (Some _ | None), false ->
                decide key text [] (Printf.sprintf "no: no rule sets %s" f);
                []
          in
          draft true @ draft false
      | TBool | TString | TState _ | TEnum _ | TSet _ | TMap _ | TRef _ | TNamed _ -> [])
    (List.tl (entity_fields spec))

(* What drafting needs besides the spec: [decide] records a question the
   spec already answers *)
type drafting = {
  spec : spec;
  terminal : string list;
  decide : string -> string -> string list -> string -> unit;
}

(* A draft, unless a temporal rule of the spec already decides it *)
let temporal dr family key text ?trigger ?reason (after, never, until) =
  match stricter_rule dr.spec ~after ~never ~until with
  | Some id ->
      dr.decide key text [ id ] (id ^ " forbids it, and lint proves or refutes " ^ id);
      []
  | None ->
      [
        { d_family = family; key; text; ask = Breaks (absence after never until); trigger; reason };
      ]

let forbidding_rule (spec : spec) state command =
  List.find_map
    (fun (rule : rule) ->
      match rule.kind with
      | StateForbidEmit { state = s; commands; _ } when s = state && List.mem command commands ->
          Some rule.id
      | StateForbidEmit _ | Ubiquitous _ | StateDriven _ | Temporal _ | EventDriven _ -> None)
    spec.rules

let emit_after_drafts dr a pinned =
  let is_terminal = List.mem a dr.terminal in
  List.concat_map
    (fun (s : signature) ->
      let c = s.sig_name in
      let key = Printf.sprintf "after:%s:emit:%s" a c in
      let text = Printf.sprintf "After %s, can %s be emitted?" a c in
      let forbids = forbidding_rule dr.spec a c in
      match
        ((if is_terminal then forbids else None), List.find_opt (fun p -> List.mem c p.emits) pinned)
      with
      | Some id, _ ->
          dr.decide key text [ id ] (Printf.sprintf "%s forbids it in %s, which is terminal" id a);
          []
      | None, Some { id; _ } ->
          dr.decide key text [ id ] (Printf.sprintf "yes: %s emits it in %s" id a);
          []
      | None, None -> temporal dr After_state key text ~trigger:a ([ Enters a ], [ Emits c ], []))
    dr.spec.commands

let enter_after_drafts dr a pinned =
  if List.mem a dr.terminal then (
    dr.decide
      (Printf.sprintf "after:%s:enter" a)
      (Printf.sprintf "After %s, can another state be entered?" a)
      [ "terminal" ]
      (Printf.sprintf
         "no: %s is terminal, and lint reports any rule that changes the state there \
          (terminal-exit)"
         a);
    [])
  else
    List.concat_map
      (fun b ->
        let key = Printf.sprintf "after:%s:enter:%s" a b in
        let text = Printf.sprintf "After %s, can %s be entered?" a b in
        match List.find_opt (fun p -> p.target = Goto b && b <> a) pinned with
        | Some { id; _ } ->
            dr.decide key text [ id ] (Printf.sprintf "yes: %s moves %s to %s" id a b);
            []
        | None -> temporal dr After_state key text ~trigger:a ([ Enters a ], [ Enters b ], []))
      dr.spec.states

let after_state_drafts dr a =
  let pinned = pinned_rules dr.spec a in
  let emits = emit_after_drafts dr a pinned in
  let enters = enter_after_drafts dr a pinned in
  emits @ enters

let twice_drafts dr =
  let commands = List.map (fun (s : signature) -> s.sig_name) dr.spec.commands in
  let all_states = List.map (fun s -> Enters s) dr.spec.states in
  let persists = commands_with dr.spec Persists in
  List.concat_map
    (fun c ->
      if List.mem c persists then (
        dr.decide ("twice:" ^ c)
          (Printf.sprintf "Can %s be emitted twice for one entity?" c)
          [ c ]
          (Printf.sprintf "yes, by design: %s persists the state, so every change emits it" c);
        [])
      else
        temporal dr Emitted_twice ("twice:" ^ c)
          (Printf.sprintf "Can %s be emitted twice for one entity?" c)
          ([ Emits c ], [ Emits c ], [])
        @ temporal dr Emitted_again_in_state ("again-in-state:" ^ c)
            (Printf.sprintf "After %s is emitted, can it be emitted again before the state changes?"
               c)
            ([ Emits c ], [ Emits c ], all_states))
    commands

let reentered_drafts dr =
  List.concat_map
    (fun s ->
      let key = "reenter:" ^ s
      and text = Printf.sprintf "Can %s be entered again after it was left?" s in
      if List.mem s dr.terminal then (
        dr.decide key text [ "terminal" ]
          (Printf.sprintf "no: %s is terminal, so it is never left" s);
        [])
      else temporal dr Reentered key text ~trigger:s ([ Enters s ], [ Enters s ], []))
    dr.spec.states

let reaches_drafts dr ~marked =
  List.concat_map
    (fun a ->
      if List.mem a dr.terminal || List.mem a marked || a = dr.spec.initial.init_state then []
      else
        let pinned = pinned_rules dr.spec a in
        List.concat_map
          (fun b ->
            if b = a then []
            else
              let key = Printf.sprintf "reach:%s:%s" a b in
              let text = Printf.sprintf "Once in %s, can %s be reached later?" a b in
              match List.find_opt (fun p -> p.target = Goto b) pinned with
              | Some { id; _ } ->
                  dr.decide key text [ id ] (Printf.sprintf "yes: %s moves %s to %s" id a b);
                  []
              | None -> temporal dr Reaches key text ~trigger:a ([ Enters a ], [ Enters b ], []))
          dr.spec.states)
    dr.spec.states

let drafts (spec : spec) ~marked =
  let terminal = terminal_states spec in
  let decided = ref [] in
  let decide key text by how = decided := !decided @ [ { d_key = key; d_text = text; by; how } ] in
  let dr = { spec; terminal; decide } in
  let marked = List.filter (fun s -> not (List.mem s terminal)) marked in
  let after = List.concat_map (after_state_drafts dr) (terminal @ marked) in
  let twice = twice_drafts dr in
  let reentered = reentered_drafts dr in
  let reaches = reaches_drafts dr ~marked in
  let monotone = monotone_drafts spec ~decide in
  let patterns =
    List.concat_map
      (fun (h : Patterns.hint) ->
        temporal dr (Pattern h.kind) h.key h.text ?trigger:h.trigger ~reason:h.reason
          (h.after, h.never, h.until))
      (Patterns.recognise spec ~marked)
  in
  (after @ twice @ reentered @ reaches @ monotone @ patterns, !decided)

(* --- Answering --- *)

type probe = Question of int | Reach of string

let monitor_id i = Printf.sprintf "Q%d" i

(* The spec with the patterns as its only temporal rules, [Q0], [Q1], ... *)
let monitored (spec : spec) patterns =
  let others =
    List.filter
      (fun (r : rule) ->
        match r.kind with
        | Temporal _ -> false
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | EventDriven _ -> true)
      spec.rules
  in
  {
    spec with
    rules =
      others
      @ List.mapi
          (fun i p -> { id = monitor_id i; kind = Temporal p; line = 0; critical = false })
          patterns;
  }

(* The fewest transitions from the initial state to each state, over the
   states rules' guards can fire in and their targets *)
let distances (spec : spec) =
  let edges =
    List.concat_map
      (fun (rule : rule) ->
        match rule.kind with
        | EventDriven { guard; outcome = Transition { target; _ }; _ } ->
            List.map
              (fun from -> (from, match target with Goto s -> s | Stay -> from))
              (guard_states spec guard)
        | EventDriven { outcome = Reject _ | Ignore _; _ }
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
            [])
      spec.rules
  in
  let rec go dist frontier n =
    let next =
      List.sort_uniq compare
        (List.filter_map
           (fun (a, b) ->
             if List.mem a frontier && not (List.mem_assoc b dist) then Some b else None)
           edges)
    in
    if next = [] then dist else go (dist @ List.map (fun s -> (s, n)) next) next (n + 1)
  in
  let start = spec.initial.init_state in
  go [ (start, 0) ] [ start ] 1

let rank (spec : spec) (d : draft) answer ~recorded =
  let terminal = terminal_states spec in
  let irreversible c = List.mem c (commands_with spec Irreversible) in
  let base, why =
    match answer with
    | No_proved | No_within _ -> (5, Option.to_list d.reason)
    | Yes _ -> (
        match (d.d_family, d.ask) with
        | After_state, Breaks (Absence { after = [ Enters a ]; _ }) ->
            if List.mem a terminal then (100, [ Printf.sprintf "%s is terminal" a ])
            else (80, [ Printf.sprintf "%s is marked" a ])
        | Emitted_twice, Breaks (Absence { never = [ Emits c ]; _ }) ->
            if irreversible c then (90, [ c ^ " is irreversible" ]) else (50, [])
        | Emitted_again_in_state, Breaks (Absence { never = [ Emits c ]; _ }) ->
            if irreversible c then (85, [ c ^ " is irreversible" ]) else (45, [])
        | Decreases, _ -> (55, [])
        | Reentered, _ -> (40, [])
        | Reaches, _ -> (30, [])
        | Increases, _ -> (15, [])
        | Pattern _, _ -> (95, Option.to_list d.reason)
        | (After_state | Emitted_twice | Emitted_again_in_state), _ -> (40, []))
  in
  let final =
    match (answer, d.trigger) with
    | Yes _, Some a when Patterns.sounds_final a && not (List.mem a terminal) ->
        [ (25, Printf.sprintf "%s sounds final" a) ]
    | (Yes _ | No_proved | No_within _), _ -> []
  in
  let backwards =
    match (answer, d.ask) with
    | Yes _, Breaks (Absence { after = [ Enters a ]; never = [ Enters b ]; _ }) when a <> b -> (
        let dist = distances spec in
        match (List.assoc_opt a dist, List.assoc_opt b dist) with
        | Some da, Some db when db < da -> [ (10, Printf.sprintf "%s comes before %s" b a) ]
        | Some _, Some _ | None, _ | _, None -> [])
    | (Yes _ | No_proved | No_within _), _ -> []
  in
  let changed =
    match recorded with
    | Some r when r <> says_yes answer ->
        [
          ( 200,
            Printf.sprintf "the answer changed since it was recorded as %s"
              (if r then "yes" else "no") );
        ]
    | Some _ | None -> []
  in
  let bonuses = final @ backwards @ changed in
  (base + List.fold_left (fun n (k, _) -> n + k) 0 bonuses, why @ List.map snd bonuses)

let last_rule = function
  | Yes (path : Ears.Finding.counterexample) -> (
      match List.rev path.steps with
      | { outcome = Transitioned id; _ } :: _ -> Some id
      | { outcome = Rejected _ | Ignored _ | Unhandled; _ } :: _ | [] -> None)
  | No_proved | No_within _ -> None

let family_order = function
  | After_state -> 0
  | Emitted_twice -> 1
  | Emitted_again_in_state -> 2
  | Decreases -> 3
  | Reentered -> 4
  | Reaches -> 5
  | Increases -> 6
  | Pattern _ -> 7

(* Each draft's target: the monitor of its pattern, by the pattern's index,
   or the field's change *)
let question_targets ts drafts =
  let _, targets =
    List.fold_left
      (fun (j, acc) (i, d) ->
        match d.ask with
        | Breaks _ ->
            let id = monitor_id j in
            (j + 1, acc @ [ Bmc.At_step (Question i, fun st e -> Ts.violates ts st e id) ])
        | Changes { field; down } ->
            (j, acc @ [ Bmc.At_step (Question i, Ts.moves ts ~field ~down) ]))
      (0, [])
      (List.mapi (fun i d -> (i, d)) drafts)
  in
  targets

(* A question about a state no path reaches is answered by unreachable-state *)
let split_unreached ~unreachable ~completed_depth drafts =
  List.partition_map
    (fun (i, d) ->
      match d.trigger with
      | Some a when unreachable a ->
          Either.Right
            {
              d_key = d.key;
              d_text = d.text;
              by = [ "unreachable-state" ];
              how = Printf.sprintf "no: no path of up to %d steps reaches %s" completed_depth a;
            }
      | Some _ | None -> Either.Left (i, d))
    (List.mapi (fun i d -> (i, d)) drafts)

(* Strengthening, then Spacer, for what no path does *)
let prove_draft ~imported_specs ~elaborated ~proof_timeout_ms ~budget ~completed_depth (d : draft) =
  let bad, system, monitors =
    match d.ask with
    | Breaks p ->
        let small =
          Ts.create (Symbolic.create ~imported_specs ~temporal:true (monitored elaborated [ p ]))
        in
        (Chc.Bad_step (fun st e -> Ts.violates small st e (monitor_id 0)), small, [ monitor_id 0 ])
    | Changes { field; down } ->
        let base = Ts.create (Symbolic.create ~imported_specs elaborated) in
        (Chc.Bad_step (Ts.moves base ~field ~down), base, [])
  in
  match
    Safety.settle system ~depth:0 ~timeout_ms:proof_timeout_ms ~budget
      ~candidates:(Lemmas.candidates system ~monitors)
      ~read:(fun _ _ _ -> ())
      [ ((), bad) ]
  with
  | [ (_, Proved _) ] -> No_proved
  | [ (_, Violated { path; _ }) ] -> Yes path
  | [ (_, Bounded _) ] | [] | _ :: _ :: _ -> No_within completed_depth

(* "Again before the state changes" only matters when twice can happen *)
let drop_unreachable_repeats answers =
  let yes key = List.exists (fun (_, d, a) -> d.key = key && says_yes a) answers in
  List.filter
    (fun (_, d, _) ->
      match d.d_family with
      | Emitted_again_in_state ->
          let prefix = String.length "again-in-state:" in
          yes ("twice:" ^ String.sub d.key prefix (String.length d.key - prefix))
      | After_state | Emitted_twice | Reentered | Reaches | Decreases | Increases | Pattern _ ->
          true)
    answers

let to_question spec ~recorded (d : draft) answer =
  let recorded = List.assoc_opt d.key recorded in
  let score, why = rank spec d answer ~recorded in
  {
    key = d.key;
    family = d.d_family;
    text = d.text;
    pattern = (match d.ask with Breaks p -> Some p | Changes _ -> None);
    answer;
    last_rule = last_rule answer;
    score;
    why;
    recorded;
  }

let ask ?(imported_specs = []) ?(depth = Bmc.default_depth) ?(proof_timeout_ms = 1000)
    ?(budget_ms = 10_000) ?(guarantee_budget_ms = 5000) ?(marked = []) ?(recorded = [])
    ?(observed = []) (spec : spec) =
  let elaborated = Ears.Elaborate.spec spec in
  let drafts, decided = drafts spec ~marked in
  let patterns =
    List.filter_map (fun d -> match d.ask with Breaks p -> Some p | Changes _ -> None) drafts
  in
  let ts =
    Ts.create (Symbolic.create ~imported_specs ~temporal:true (monitored elaborated patterns))
  in
  let targets = question_targets ts drafts in
  let reach =
    List.map
      (fun s -> Bmc.At_state (Reach s, fun st -> Symbolic.in_state (Ts.symbolic ts) st s))
      spec.states
  in
  let { Bmc.outcomes; completed_depth } =
    Bmc.search_bounded ~budget_ms:Z3_check.default_bmc_budget_ms ts ~depth (targets @ reach)
  in
  let reached probe =
    match List.assoc_opt probe outcomes with
    | Some (Bmc.Reached path | Bmc.Reached_reordered { path; _ }) -> Some path
    | Some (Bmc.Unreached | Bmc.Gave_up _) | None -> None
  in
  let unreachable s =
    completed_depth > 0 && s <> spec.initial.init_state && reached (Reach s) = None
  in
  let drafts, unreached_decided = split_unreached ~unreachable ~completed_depth drafts in
  (* the most important families first *)
  let budget = Safety.budget budget_ms in
  let prove = prove_draft ~imported_specs ~elaborated ~proof_timeout_ms ~budget ~completed_depth in
  let answers =
    List.map (fun (i, d) -> (i, d, reached (Question i))) drafts
    |> List.stable_sort (fun (_, a, _) (_, b, _) ->
        compare (family_order a.d_family) (family_order b.d_family))
    |> List.map (fun (i, d, path) ->
        ( i,
          d,
          match path with
          | Some path -> Yes path
          | None -> if proof_timeout_ms > 0 then prove d else No_within completed_depth ))
    |> List.sort (fun (i, _, _) (j, _, _) -> compare i j)
    |> drop_unreachable_repeats
  in
  let questions =
    List.map (fun (_, d, answer) -> to_question spec ~recorded d answer) answers
    |> List.stable_sort (fun a b -> compare b.score a.score)
  in
  let guarantees =
    if guarantee_budget_ms > 0 then
      Guarantees.find ~imported_specs ~budget_ms:guarantee_budget_ms ~proof_timeout_ms ~observed
        spec
    else []
  in
  { questions; decided = decided @ unreached_decided; guarantees; depth = completed_depth }

(* --- Suggested rules --- *)

let fresh_ids = fresh_rule_ids

let suggested_rule ~id q =
  Option.map (fun p -> Printf.sprintf "[%s] %s." id (string_of_pattern p)) q.pattern

(* --- Temporal guarantees --- *)

type temporal_guarantee = { keys : string list; pattern : Ears.Ast.pattern }

(* Absences with the same trigger and no [until], as one: after S, never
   A or B *)
let merge = function
  | ( (Absence { after; never = n1; until = [] }, keys1),
      (Absence { after = a2; never = n2; until = [] }, keys2) )
    when after = a2 ->
      Some
        ( Absence { after; never = n1 @ List.filter (fun o -> not (List.mem o n1)) n2; until = [] },
          keys1 @ keys2 )
  | _ -> None

let temporal_guarantees (r : result) =
  let proved =
    List.filter_map
      (fun q ->
        match (q.answer, q.pattern, q.family) with
        | No_proved, Some p, (After_state | Emitted_twice | Pattern _) -> Some (p, [ q.key ])
        | No_proved, Some _, (Emitted_again_in_state | Reentered | Reaches | Decreases | Increases)
        | No_proved, None, _
        | (Yes _ | No_within _), _, _ ->
            None)
      r.questions
  in
  List.fold_left
    (fun acc g ->
      let rec into = function
        | [] -> [ g ]
        | x :: rest -> ( match merge (x, g) with Some m -> m :: rest | None -> x :: into rest)
      in
      into acc)
    [] proved
  |> List.map (fun (pattern, keys) -> { keys; pattern })

let temporal_rule ~id g = Printf.sprintf "[%s] %s." id (string_of_pattern g.pattern)
