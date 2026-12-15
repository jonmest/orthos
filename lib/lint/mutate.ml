open Ears.Ast
open Ears.Finding

type mutant = { rule_id : string; description : string; spec : spec }

type status =
  | Killed of string
  | Survived of { path : counterexample; other : Distinguish.behaviour }
  | Equivalent of { proved : bool; depth : int }
  | Unsettled of string

type result_entry = { rule_id : string; description : string; status : status }

type report = {
  domain : string;
  total : int;
  killed : int;
  survived : int;
  equivalent : int;
  entries : result_entry list;
}

let join_and = function
  | [] -> BoolLit true
  | [ e ] -> e
  | e :: rest -> List.fold_left (fun acc x -> BinOp (And, acc, x)) e rest

let is_status_pin states = function
  | BinOp (Eq, Var v, (Var s | StateLit s)) when v = state_field && List.mem s states -> true
  | BinOp (Eq, (Var s | StateLit s), Var v) when v = state_field && List.mem s states -> true
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte | And | Or | Implies | Add | Sub | Mul | Div | Mod), _, _)
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      false

(* Flip one comparison operator inside an expression (skipping status == S). *)
let rec flip_comparisons states = function
  | BinOp (((Lt | Lte | Gt | Gte | Eq | Neq) as op), l, r) as e ->
      if is_status_pin states e then []
      else
        let flipped =
          match op with
          | Lt -> Lte
          | Lte -> Lt
          | Gt -> Gte
          | Gte -> Gt
          | Eq -> Neq
          | Neq -> Eq
          | And | Or | Implies | Add | Sub | Mul | Div | Mod -> op
        in
        [
          ( Printf.sprintf "flip `%s` to `%s` in `%s`" (string_of_binop op)
              (string_of_binop flipped) (string_of_expr e),
            BinOp (flipped, l, r) );
        ]
  | BinOp (((And | Or | Implies) as op), l, r) ->
      List.map (fun (d, l') -> (d, BinOp (op, l', r))) (flip_comparisons states l)
      @ List.map (fun (d, r') -> (d, BinOp (op, l, r'))) (flip_comparisons states r)
  | Not e -> List.map (fun (d, e') -> (d, Not e')) (flip_comparisons states e)
  | BinOp ((Add | Sub | Mul | Div | Mod), _, _)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | In _ | Index _ | FieldAccess _ | Call _ ->
      []

let replace_rule (spec : spec) idx new_rule =
  { spec with rules = List.mapi (fun i r -> if i = idx then new_rule else r) spec.rules }

let without i xs = List.filteri (fun j _ -> j <> i) xs

(* Guard mutants: drop a conjunct that does not pin the status, or flip a
   comparison *)
let guard_mutants (spec : spec) guard =
  match guard with
  | None -> []
  | Some g ->
      let parts = conjuncts g in
      let dropped =
        if List.length parts < 2 then []
        else
          List.concat
            (List.mapi
               (fun i part ->
                 if is_status_pin spec.states part then []
                 else
                   [
                     ( Printf.sprintf "drop guard conjunct `%s`" (string_of_expr part),
                       Some (join_and (without i parts)) );
                   ])
               parts)
      in
      dropped @ List.map (fun (d, g') -> (d, Some g')) (flip_comparisons spec.states g)

let target_text = function Goto s -> s | Stay -> "the same state (stay)"

(* Off by one, and a sum for a difference (or the other way): the slips an
   update to a number is prone to *)
let update_slips (spec : spec) (field, rhs) =
  let numeric =
    match List.assoc_opt field spec.fields with
    | Some (TInt | TNamed _) -> true
    | Some (TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _) | None -> false
  in
  if not numeric then []
  else
    (Printf.sprintf "set `%s` one more" field, BinOp (Add, rhs, IntLit 1))
    ::
    (match rhs with
    | BinOp (Add, l, r) ->
        [ (Printf.sprintf "subtract instead of add in `%s`" field, BinOp (Sub, l, r)) ]
    | BinOp (Sub, l, r) ->
        [ (Printf.sprintf "add instead of subtract in `%s`" field, BinOp (Add, l, r)) ]
    | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte | And | Or | Implies | Mul | Div | Mod), _, _)
    | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
    | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
        [])

(* Outcome mutants: another target, a dropped or slipped update, a dropped
   command, and a reject for an ignore (or the other way) *)
let outcome_mutants (spec : spec) = function
  | Transition ({ target; updates; commands } as tr) ->
      let retargets =
        List.filter_map
          (fun t ->
            if t = target then None
            else
              Some
                ( Printf.sprintf "go to %s instead of %s" (target_text t) (target_text target),
                  Transition { tr with target = t } ))
          (Stay :: List.map (fun s -> Goto s) spec.states)
      in
      let dropped_updates =
        List.mapi
          (fun i (f, _) ->
            ( Printf.sprintf "drop update to `%s`" f,
              Transition { tr with updates = without i updates } ))
          updates
      in
      let slipped =
        List.concat
          (List.mapi
             (fun i (f, rhs) ->
               List.map
                 (fun (d, rhs') ->
                   ( d,
                     Transition
                       {
                         tr with
                         updates = List.mapi (fun j u -> if j = i then (f, rhs') else u) updates;
                       } ))
                 (update_slips spec (f, rhs)))
             updates)
      in
      let dropped_commands =
        List.mapi
          (fun i (c : command_emit) ->
            ( Printf.sprintf "drop emitted command `%s`" c.cmd_name,
              Transition { tr with commands = without i commands } ))
          commands
      in
      retargets @ dropped_updates @ slipped @ dropped_commands
  | Reject reason -> [ ("ignore instead of reject", Ignore reason) ]
  | Ignore reason -> [ ("reject instead of ignore", Reject reason) ]

let event_of (r : rule) =
  match r.kind with
  | EventDriven { event; _ } -> Some event
  | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None

(* Rule mutants: drop the rule when another handles its event (so the
   events handled stay the same), or try it before the previous rule for
   its event *)
let rule_mutants (spec : spec) idx (r : rule) =
  let same_event =
    List.filter_map
      (fun (i, (r' : rule)) -> if i <> idx && event_of r' = event_of r then Some i else None)
      (List.mapi (fun i r -> (i, r)) spec.rules)
  in
  let dropped =
    if same_event = [] then []
    else [ ("drop the rule", { spec with rules = without idx spec.rules }) ]
  in
  let earlier = List.filter (fun i -> i < idx) same_event in
  let moved =
    match List.rev earlier with
    | [] -> []
    | prev :: _ ->
        let other = List.nth spec.rules prev in
        let rules =
          List.mapi (fun i x -> if i = prev then r else if i = idx then other else x) spec.rules
        in
        [ (Printf.sprintf "try it before %s" other.id, { spec with rules }) ]
  in
  dropped @ moved

let mutate_rule (spec : spec) idx (r : rule) =
  match r.kind with
  | EventDriven ({ guard; outcome; _ } as ed) ->
      let of_kind (description, kind) =
        { rule_id = r.id; description; spec = replace_rule spec idx { r with kind } }
      in
      List.map
        (fun (d, g) -> of_kind (d, EventDriven { ed with guard = g }))
        (guard_mutants spec guard)
      @ List.map
          (fun (d, o) -> of_kind (d, EventDriven { ed with outcome = o }))
          (outcome_mutants spec outcome)
      @ List.map
          (fun (description, spec) -> { rule_id = r.id; description; spec })
          (rule_mutants spec idx r)
  | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> []

(* At most [n] of the mutants, spread over the whole list so that every
   rule gets some *)
let spread n xs =
  let len = List.length xs in
  if len <= n then xs else List.filteri (fun i _ -> i * n / len <> (i + 1) * n / len) xs

let generate ?(imported_specs = []) ?(max_mutants = 60) (spec : spec) =
  List.concat (List.mapi (mutate_rule spec) spec.rules)
  |> List.filter (fun (m : mutant) ->
      Ears.Finding.errors (Ears.Typecheck.check ~imported_specs m.spec) = [])
  |> spread max_mutants

(* What became of a mutant. One that behaves like the spec on every path
   of the depth is equivalent whatever the checks say, so they run only on
   one that does not: lint, then [extra_kill] *)
let status_of ~imported_specs ~depth ?extra_kill spec (m : mutant) =
  match Distinguish.first_difference ~imported_specs ~depth spec ~other:m.spec with
  | Same_within n -> Equivalent { proved = false; depth = n }
  | Same -> Equivalent { proved = true; depth }
  | (Differs _ | Gave_up _) as difference -> (
      let res =
        Z3_check.lint ~imported_specs ~depth ~bmc_budget_ms:2000 ~proof_timeout_ms:0 m.spec
      in
      match List.find_opt (fun f -> f.severity = Error) res.findings with
      | Some f -> Killed (string_of_kind f.kind)
      | None -> (
          match (Option.bind extra_kill (fun fn -> fn m.spec), difference) with
          | Some reason, _ -> Killed reason
          | None, Differs { path; other } -> Survived { path; other }
          | None, Gave_up why -> Unsettled why
          | None, Same_within n -> Equivalent { proved = false; depth = n }
          | None, Same -> Equivalent { proved = true; depth }))

let run ?(imported_specs = []) ?(depth = 4) ?(max_mutants = 60) ?extra_kill (spec : spec) =
  let mutants = generate ~imported_specs ~max_mutants spec in
  let entries =
    List.map
      (fun (m : mutant) ->
        {
          rule_id = m.rule_id;
          description = m.description;
          status = status_of ~imported_specs ~depth ?extra_kill spec m;
        })
      mutants
  in
  let count p = List.length (List.filter (fun e -> p e.status) entries) in
  let killed =
    count (function Killed _ -> true | Survived _ | Equivalent _ | Unsettled _ -> false)
  and equivalent =
    count (function Equivalent _ -> true | Killed _ | Survived _ | Unsettled _ -> false)
  in
  let total = List.length entries in
  {
    domain = spec.domain;
    total;
    killed;
    survived = total - killed - equivalent;
    equivalent;
    entries;
  }

let kill_rate (r : report) =
  let counted = r.total - r.equivalent in
  if counted = 0 then 100.0 else float_of_int r.killed /. float_of_int counted *. 100.0

let pre_state (path : counterexample) =
  match List.rev path.steps with
  | _ :: (before : step) :: _ -> before.state
  | [ _ ] | [] -> path.initial

(* What a step does, in words: its outcome, the fields it changes and the
   commands it emits *)
let describe ~before outcome commands after =
  let changes =
    match Ears.Finding.field_changes ~before ~after with
    | [] -> "no state change"
    | cs -> String.concat ", " (List.map Ears.Finding.string_of_field_change cs)
  in
  let emits =
    match commands with
    | [] -> "emits nothing"
    | cs -> "emits " ^ String.concat ", " (List.map Ears.Finding.string_of_emitted cs)
  in
  Printf.sprintf "%s; %s; %s" (Ears.Finding.string_of_step_outcome outcome) changes emits

let question (path : counterexample) (other : Distinguish.behaviour) =
  let before = pre_state path in
  let last = List.nth path.steps (List.length path.steps - 1) in
  ( describe ~before last.outcome last.commands last.state,
    describe ~before other.outcome other.commands other.state )

let indent text =
  String.concat "\n"
    (List.map (fun l -> if l = "" then l else "  " ^ l) (String.split_on_char '\n' text))

let to_text (r : report) =
  let buf = Buffer.create 512 in
  Printf.bprintf buf "Mutation testing (%s): %d/%d killed (%.1f%%), %d survived, %d equivalent\n"
    r.domain r.killed (r.total - r.equivalent) (kill_rate r) r.survived r.equivalent;
  List.iter
    (fun (e : result_entry) ->
      match e.status with
      | Killed _ -> ()
      | Equivalent { proved = true; _ } ->
          Printf.bprintf buf "  EQUIVALENT [%s]: %s (proved: no path tells it apart)\n" e.rule_id
            e.description
      | Equivalent { proved = false; depth } ->
          Printf.bprintf buf "  EQUIVALENT [%s]: %s (no path of up to %d steps tells it apart)\n"
            e.rule_id e.description depth
      | Unsettled why ->
          Printf.bprintf buf "  SURVIVED [%s]: %s (no difference found: Z3 gave up: %s)\n" e.rule_id
            e.description why
      | Survived { path; other } ->
          let spec_does, mutant_does = question path other in
          Printf.bprintf buf "  SURVIVED [%s]: %s\n" e.rule_id e.description;
          Printf.bprintf buf "    On this path the two differ at the last step:\n%s\n"
            (indent (Ears.Finding.format_counterexample path));
          Printf.bprintf buf "    The spec:   %s\n    The mutant: %s\n" spec_does mutant_does;
          Printf.bprintf buf
            "    Which is right? If the spec, pin it (orthos harden --only mutants --scenarios \
             FILE --capture); if the mutant, change %s.\n"
            e.rule_id)
    r.entries;
  Buffer.contents buf
