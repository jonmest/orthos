open Ears.Ast

let check_supported (spec : spec) : (unit, string) result =
  if spec.imports <> [] then Error "Lean 4 export does not yet support imported sub-machines"
  else if spec.fns <> [] then
    Error "Lean 4 export does not yet support uninterpreted pure functions"
  else if spec.configs <> [] then Error "Lean 4 export does not yet support symbolic config values"
  else
    let rec ty_ok = function
      | TInt | TBool | TString | TState _ | TEnum _ -> true
      | TNamed n -> ty_ok n.named_base
      | TSet _ | TMap _ | TRef _ -> false
    in
    match List.find_opt (fun (_, t) -> not (ty_ok t)) spec.fields with
    | Some (f, t) ->
        Error
          (Printf.sprintf "Lean 4 export does not yet support field %s of type %s" f
             (string_of_ty t))
    | None -> (
        match
          List.find_opt
            (fun (ev : signature) -> List.exists (fun (_, t) -> not (ty_ok t)) ev.sig_params)
            spec.events
        with
        | Some ev ->
            Error
              (Printf.sprintf
                 "Lean 4 export does not yet support collection/ref parameters in event %s"
                 ev.sig_name)
        | None -> Ok ())

let rec lean_ty = function
  | TInt -> "Int"
  | TBool -> "Bool"
  | TString -> "String"
  | TState _ -> "Status"
  | TEnum e -> e
  | TNamed n -> lean_ty n.named_base
  | TSet _ | TMap _ | TRef _ -> "Int"

let lean_ident s =
  match s with
  | "end" | "in" | "match" | "with" | "def" | "theorem" | "where" | "let" | "if" | "then" | "else"
  | "by" | "fun" | "type" | "structure" | "inductive" | "namespace" | "open" ->
      s ^ "_"
  | _ -> s

let sanitize_rule_id id = String.map (fun c -> if c = '-' then '_' else c) id

let rec emit_expr ~state_var ~params (e : expr) : string =
  match e with
  | IntLit n -> if n < 0 then Printf.sprintf "(%d)" n else string_of_int n
  | BoolLit true -> "true"
  | BoolLit false -> "false"
  | StringLit s -> Printf.sprintf "%S" s
  | StateLit s -> Printf.sprintf "Status.%s" s
  | EnumLit (en, v) -> Printf.sprintf "%s.%s" en v
  | QualState (m, s) -> Printf.sprintf "%s.%s" m s
  | Var v ->
      if List.mem v params then lean_ident v else Printf.sprintf "%s.%s" state_var (lean_ident v)
  | Not a -> Printf.sprintf "(¬ (%s))" (emit_prop ~state_var ~params a)
  | BinOp (And, l, r) ->
      Printf.sprintf "(%s ∧ %s)" (emit_prop ~state_var ~params l) (emit_prop ~state_var ~params r)
  | BinOp (Or, l, r) ->
      Printf.sprintf "(%s ∨ %s)" (emit_prop ~state_var ~params l) (emit_prop ~state_var ~params r)
  | BinOp (Implies, l, r) ->
      Printf.sprintf "(%s → %s)" (emit_prop ~state_var ~params l) (emit_prop ~state_var ~params r)
  | BinOp (Eq, l, r) ->
      Printf.sprintf "(%s = %s)" (emit_expr ~state_var ~params l) (emit_expr ~state_var ~params r)
  | BinOp (Neq, l, r) ->
      Printf.sprintf "(%s ≠ %s)" (emit_expr ~state_var ~params l) (emit_expr ~state_var ~params r)
  | BinOp (Lt, l, r) ->
      Printf.sprintf "(%s < %s)" (emit_expr ~state_var ~params l) (emit_expr ~state_var ~params r)
  | BinOp (Lte, l, r) ->
      Printf.sprintf "(%s ≤ %s)" (emit_expr ~state_var ~params l) (emit_expr ~state_var ~params r)
  | BinOp (Gt, l, r) ->
      Printf.sprintf "(%s > %s)" (emit_expr ~state_var ~params l) (emit_expr ~state_var ~params r)
  | BinOp (Gte, l, r) ->
      Printf.sprintf "(%s ≥ %s)" (emit_expr ~state_var ~params l) (emit_expr ~state_var ~params r)
  | BinOp (Add, l, r) ->
      Printf.sprintf "(%s + %s)" (emit_expr ~state_var ~params l) (emit_expr ~state_var ~params r)
  | BinOp (Sub, l, r) ->
      Printf.sprintf "(%s - %s)" (emit_expr ~state_var ~params l) (emit_expr ~state_var ~params r)
  | BinOp (Mul, l, r) ->
      Printf.sprintf "(%s * %s)" (emit_expr ~state_var ~params l) (emit_expr ~state_var ~params r)
  | BinOp (Div, l, r) ->
      Printf.sprintf "(%s / %s)" (emit_expr ~state_var ~params l) (emit_expr ~state_var ~params r)
  | BinOp (Mod, l, r) ->
      Printf.sprintf "(%s %% %s)" (emit_expr ~state_var ~params l) (emit_expr ~state_var ~params r)
  | Quant (q, v, en, body) ->
      let qkw = match q with All -> "∀" | Any -> "∃" in
      Printf.sprintf "(%s %s : %s, %s)" qkw (lean_ident v) en
        (emit_prop ~state_var ~params:(v :: params) body)
  | In _ | Index _ | FieldAccess _ | Call _ -> "True"

and emit_prop ~state_var ~params (e : expr) : string =
  match e with
  | BoolLit true -> "True"
  | BoolLit false -> "False"
  | Var _ -> Printf.sprintf "(%s = true)" (emit_expr ~state_var ~params e)
  | Not _ | BinOp ((And | Or | Implies | Eq | Neq | Lt | Lte | Gt | Gte), _, _) | Quant _ ->
      emit_expr ~state_var ~params e
  | IntLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
  | BinOp ((Add | Sub | Mul | Div | Mod), _, _)
  | In _ | Index _ | FieldAccess _ | Call _ ->
      Printf.sprintf "(%s = true)" (emit_expr ~state_var ~params e)

let add buf fmt = Printf.bprintf buf fmt

let emit_status buf (spec : spec) =
  add buf "inductive Status where\n";
  List.iter (fun st -> add buf "  | %s\n" st) spec.states;
  add buf "  deriving DecidableEq, Repr\n\n"

let emit_enums buf (spec : spec) =
  List.iter
    (fun (en : enum_decl) ->
      add buf "inductive %s where\n" en.enum_name;
      List.iter (fun v -> add buf "  | %s\n" v) en.enum_values;
      add buf "  deriving DecidableEq, Repr\n\n")
    spec.enums

let emit_state_structure buf non_status_fields =
  add buf "structure State where\n";
  add buf "  status : Status\n";
  List.iter (fun (f, ty) -> add buf "  %s : %s\n" (lean_ident f) (lean_ty ty)) non_status_fields;
  add buf "  deriving DecidableEq, Repr\n\n"

let emit_events buf (spec : spec) =
  add buf "inductive Event where\n";
  if spec.events = [] then add buf "  | NoEvent\n"
  else
    List.iter
      (fun (ev : signature) ->
        match ev.sig_params with
        | [] -> add buf "  | %s\n" ev.sig_name
        | ps ->
            let args =
              String.concat " "
                (List.map (fun (p, t) -> Printf.sprintf "(%s : %s)" (lean_ident p) (lean_ty t)) ps)
            in
            add buf "  | %s %s\n" ev.sig_name args)
      spec.events;
  add buf "  deriving DecidableEq, Repr\n\n"

(* The invariant rules as (rule id, Lean proposition over [s]) *)
let invariant_rules (spec : spec) =
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | Ubiquitous { predicate; _ } -> Some (r.id, emit_prop ~state_var:"s" ~params:[] predicate)
      | StateDriven { state; predicate; _ } ->
          Some
            ( r.id,
              Printf.sprintf "(s.status = Status.%s → %s)" state
                (emit_prop ~state_var:"s" ~params:[] predicate) )
      | StateForbidEmit _ | EventDriven _ | Temporal _ -> None)
    spec.rules

let emit_invariants buf inv_rules =
  List.iter
    (fun (id, prop) ->
      add buf "def inv_%s (s : State) : Prop :=\n  %s\n\n" (sanitize_rule_id id) prop)
    inv_rules;
  let all_invs_body =
    match inv_rules with
    | [] -> "True"
    | rs ->
        String.concat " ∧\n  "
          (List.map (fun (id, _) -> Printf.sprintf "inv_%s s" (sanitize_rule_id id)) rs)
  in
  add buf "def all_invs (s : State) : Prop :=\n  %s\n\n" all_invs_body

let emit_init buf (spec : spec) inv_rules =
  let init_clauses =
    [ Printf.sprintf "s.status = Status.%s" spec.initial.init_state ]
    @ (match spec.initial.init_where with
      | Some w -> [ emit_prop ~state_var:"s" ~params:[] w ]
      | None -> [])
    @ if inv_rules <> [] then [ "all_invs s" ] else []
  in
  add buf "def init (s : State) : Prop :=\n  %s\n\n" (String.concat " ∧\n  " init_clauses)

(* The sanitized IDs of the rules that move or keep the state: the branches of [step] *)
let branch_ids (spec : spec) =
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | EventDriven { outcome = Transition _; _ } -> Some (sanitize_rule_id r.id)
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          None)
    spec.rules

(* The binders and the pattern of the event a rule handles *)
let event_binding (spec : spec) event =
  let ev_sig = List.find_opt (fun (s : signature) -> s.sig_name = event) spec.events in
  match ev_sig with
  | Some { sig_params = _ :: _ as ps; _ } ->
      let binders =
        String.concat " "
          (List.map (fun (p, t) -> Printf.sprintf "(%s : %s)" (lean_ident p) (lean_ty t)) ps)
      in
      let args = String.concat " " (List.map (fun (p, _) -> lean_ident p) ps) in
      (Some binders, Printf.sprintf "Event.%s %s" event args)
  | Some { sig_params = []; _ } | None -> (None, Printf.sprintf "Event.%s" event)

(* The transition predicate of one rule and its consecution theorem *)
let emit_branch buf (spec : spec) ~non_status_fields ~inv_names_csv (r : rule) =
  match r.kind with
  | EventDriven { event; params; guard; outcome = Transition { target; updates; _ }; _ } ->
      let sid = sanitize_rule_id r.id in
      let pnames = List.map fst params in
      let binders_opt, ev_pat = event_binding spec event in
      let conds =
        [ Printf.sprintf "e = %s" ev_pat ]
        @ (match guard with Some g -> [ emit_prop ~state_var:"s" ~params:pnames g ] | None -> [])
        @ [
            (match target with
            | Goto st -> Printf.sprintf "s'.status = Status.%s" st
            | Stay -> "s'.status = s.status");
          ]
        @ List.map
            (fun (f, _) ->
              match List.assoc_opt f updates with
              | Some rhs ->
                  Printf.sprintf "s'.%s = %s" (lean_ident f)
                    (emit_expr ~state_var:"s" ~params:pnames rhs)
              | None -> Printf.sprintf "s'.%s = s.%s" (lean_ident f) (lean_ident f))
            non_status_fields
      in
      let body =
        let inner = String.concat " ∧ " conds in
        match binders_opt with
        | Some binders -> Printf.sprintf "∃ %s, %s" binders inner
        | None -> inner
      in
      add buf "def step_%s (s : State) (e : Event) (s' : State) : Prop :=\n  %s\n\n" sid body;
      add buf
        "theorem step_%s_preserves_inv : ∀ s s' : State, ∀ e : Event, all_invs s → step_%s s e s' \
         → all_invs s' := by\n"
        sid sid;
      add buf "  intro s s' e hinv hstep\n";
      add buf "  cases s; cases s'\n";
      add buf "  simp_all [all_invs, step_%s%s]\n" sid inv_names_csv;
      add buf "  all_goals (try omega)\n\n"
  | EventDriven { outcome = Reject _ | Ignore _; _ }
  | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
      ()

let emit_step buf branches =
  let step_body =
    match branches with
    | [] -> "s' = s"
    | bs ->
        String.concat " ∨\n  "
          (List.map (fun sid -> Printf.sprintf "step_%s s e s'" sid) bs @ [ "(s' = s)" ])
  in
  add buf "def step (s : State) (e : Event) (s' : State) : Prop :=\n  %s\n\n" step_body

(* The induction theorems that compose the per-branch ones *)
let emit_composed buf branches =
  add buf "theorem init_implies_inv : ∀ s : State, init s → all_invs s := by\n";
  add buf "  intro s h\n";
  add buf "  simp_all [init, all_invs]\n\n";
  add buf
    "theorem step_preserves_inv : ∀ s s' : State, ∀ e : Event, all_invs s → step s e s' → all_invs \
     s' := by\n";
  add buf "  intro s s' e hinv hstep\n";
  if branches = [] then add buf "  subst hstep; exact hinv\n\n"
  else (
    add buf "  unfold step at hstep\n";
    let pat = String.concat " | " (List.map (fun sid -> "h_" ^ sid) branches @ [ "h_stutter" ]) in
    add buf "  rcases hstep with %s\n" pat;
    List.iter
      (fun sid -> add buf "  · exact step_%s_preserves_inv s s' e hinv h_%s\n" sid sid)
      branches;
    add buf "  · subst h_stutter; exact hinv\n\n")

(* The guards of the rules that emit one of [commands] *)
let emitting_guards (spec : spec) commands =
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | EventDriven { guard; outcome = Transition { commands = cs; _ }; _ }
        when List.exists (fun (c : command_emit) -> List.mem c.cmd_name commands) cs ->
          Some (match guard with Some g -> emit_prop ~state_var:"s" ~params:[] g | None -> "True")
      | EventDriven { outcome = Transition _ | Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          None)
    spec.rules

let emit_forbidden buf (spec : spec) ~inv_names_csv =
  List.iter
    (fun (r : rule) ->
      match r.kind with
      | StateForbidEmit { state; commands; _ } ->
          let sid = sanitize_rule_id r.id in
          let bad_body =
            match emitting_guards spec commands with
            | [] -> "False"
            | gs -> Printf.sprintf "s.status = Status.%s ∧ (%s)" state (String.concat " ∨ " gs)
          in
          add buf "def forbidden_%s (s : State) : Prop :=\n  %s\n\n" sid bad_body;
          add buf "theorem inv_implies_no_%s : ∀ s : State, all_invs s → ¬ forbidden_%s s := by\n"
            sid sid;
          add buf "  intro s hinv hbad\n";
          add buf "  cases s\n";
          add buf "  simp_all [all_invs, forbidden_%s%s]\n" sid inv_names_csv;
          add buf "  all_goals (try omega)\n\n"
      | Ubiquitous _ | StateDriven _ | EventDriven _ | Temporal _ -> ())
    spec.rules

let generate (raw_spec : spec) : (string, string) result =
  let spec = Ears.Elaborate.spec raw_spec in
  match check_supported spec with
  | Error msg -> Error msg
  | Ok () ->
      let buf = Buffer.create 4096 in
      let non_status_fields = List.filter (fun (f, _) -> f <> state_field) spec.fields in
      let inv_rules = invariant_rules spec in
      let inv_names_csv =
        String.concat "" (List.map (fun (id, _) -> ", inv_" ^ sanitize_rule_id id) inv_rules)
      in
      let branches = branch_ids spec in
      add buf "/- Auto-generated Lean 4 proof certificate for %s (Orthos Tier 2B). -/\n\n"
        spec.domain;
      add buf "namespace %s\n\n" spec.domain;
      emit_status buf spec;
      emit_enums buf spec;
      emit_state_structure buf non_status_fields;
      emit_events buf spec;
      emit_invariants buf inv_rules;
      emit_init buf spec inv_rules;
      List.iter (emit_branch buf spec ~non_status_fields ~inv_names_csv) spec.rules;
      emit_step buf branches;
      emit_composed buf branches;
      emit_forbidden buf spec ~inv_names_csv;
      add buf "end %s\n" spec.domain;
      Ok (Buffer.contents buf)

let validate_structure (src : string) : (unit, string) result =
  let len = String.length src in
  let rec scan i ~depth ~in_str =
    if i >= len then
      if in_str then Error "unterminated string literal in generated Lean 4"
      else if depth <> 0 then Error "unbalanced parentheses in generated Lean 4"
      else Ok ()
    else
      match src.[i] with
      | '\\' when in_str -> scan (i + 2) ~depth ~in_str
      | '"' -> scan (i + 1) ~depth ~in_str:(not in_str)
      | _ when in_str -> scan (i + 1) ~depth ~in_str
      | '(' -> scan (i + 1) ~depth:(depth + 1) ~in_str
      | ')' when depth = 0 -> Error "unmatched closing parenthesis in generated Lean 4"
      | ')' -> scan (i + 1) ~depth:(depth - 1) ~in_str
      | _ -> scan (i + 1) ~depth ~in_str
  in
  scan 0 ~depth:0 ~in_str:false
