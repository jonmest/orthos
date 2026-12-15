open Ears.Ast

(* An event rule, flattened *)
type event_rule = { rule : rule; event : string; guard : expr option; outcome : outcome }

type t = {
  sym : Symbolic.t;
  events : (string * (string * ty) list) list;
  rules : event_rule list;
  initial : (Symbolic.state -> Z3.Expr.expr) option;
      (** replaces the spec's valid initial states ({!with_init}) *)
}

let event_rules (spec : spec) =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { event; guard; outcome; _ } -> Some { rule; event; guard; outcome }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    spec.rules

(* The events the generated [step] accepts: those some rule handles, in
   first-occurrence order, each with its declared params *)
let handled_events (spec : spec) rules =
  List.fold_left
    (fun acc r -> if List.mem_assoc r.event acc then acc else acc @ [ (r.event, ()) ])
    [] rules
  |> List.map (fun (event, ()) ->
      match find_signature event spec.events with
      | Some s -> (event, s.sig_params)
      | None ->
          invalid_arg
            ("Transition_system.handled_events: " ^ event
           ^ " has a rule but no declaration; the type checker guarantees every rule's event is \
              declared"))

let create sym =
  let spec = Symbolic.spec sym in
  let rules = event_rules spec in
  { sym; events = handled_events spec rules; rules; initial = None }

let with_init t init = { t with initial = Some init }

let with_rules t (spec : spec) =
  let rules = event_rules spec in
  let events = handled_events (Symbolic.spec t.sym) rules in
  let names es = List.sort compare (List.map fst es) in
  if names events <> names t.events then
    invalid_arg
      "Transition_system.with_rules: the spec handles other events; callers pass a spec that \
       differs only in its rules' guards and outcomes"
  else { t with rules }

let symbolic t = t.sym
let events t = List.map fst t.events
let ctx t = Symbolic.context t.sym

let find_rule t id =
  match List.find_opt (fun r -> r.rule.id = id) t.rules with
  | Some r -> r
  | None -> invalid_arg ("Transition_system.find_rule: " ^ id ^ " is not an event rule of the spec")

(* --- Steps --- *)

type step = {
  choice : Z3.Expr.expr;  (** the index of the event in [t.events] *)
  bound : (string * Symbolic.params) list;  (** every event's params *)
}

let fresh_step t ~tag =
  let at name = if tag = "" then name else name ^ "@" ^ tag in
  let sym name ty = Z3.Expr.mk_const_s (ctx t) (at name) (Symbolic.sort_of_ty t.sym ty) in
  {
    (* An index into this system's events: never shared with another spec *)
    choice = sym (Symbolic.own_symbol t.sym "event") TInt;
    bound =
      List.map
        (fun (event, ps) ->
          (event, List.map (fun (p, ty) -> (p, sym (Symbolic.param_symbol t.sym ~event p) ty)) ps))
        t.events;
  }

let int t n = Z3.Arithmetic.Integer.mk_numeral_i (ctx t) n
let params_of step event = match List.assoc_opt event step.bound with Some ps -> ps | None -> []

let event_index t name =
  let rec go i = function
    | [] ->
        invalid_arg
          ("Transition_system.event_index: no rule handles " ^ name
         ^ ", and callers pass handled events")
    | (e, _) :: rest -> if e = name then i else go (i + 1) rest
  in
  go 0 t.events

let event_is t step name = Z3.Boolean.mk_eq (ctx t) step.choice (int t (event_index t name))
let as_event t step event = { step with choice = int t (event_index t event) }

let same_input t a b event =
  Z3.Boolean.mk_and (ctx t)
    (event_is t a event :: event_is t b event
    :: List.map2
         (fun (_, x) (_, y) -> Z3.Boolean.mk_eq (ctx t) x y)
         (params_of a event) (params_of b event))

(* State-typed params hold declared states, and params of a range type
   values in its range: the generated [parseEvent] accepts nothing else *)
let params_well_formed t step event =
  let declared = match List.assoc_opt event t.events with Some ps -> ps | None -> [] in
  Z3.Boolean.mk_and (ctx t)
    (List.filter_map
       (fun (p, ty) ->
         let z = List.assoc p (params_of step event) in
         match ty with
         | TState _ -> Some (Symbolic.in_range t.sym z)
         | TNamed _ -> Symbolic.typed_value t.sym ty z
         | TInt | TBool | TString | TRef _ | TEnum _ | TSet _ | TMap _ -> None)
       declared)

let well_formed t step =
  let ctx = ctx t in
  let in_range =
    match t.events with
    | [] -> []
    | events ->
        [
          Z3.Arithmetic.mk_ge ctx step.choice (int t 0);
          Z3.Arithmetic.mk_lt ctx step.choice (int t (List.length events));
        ]
  in
  Z3.Boolean.mk_and ctx
    (in_range @ List.map (fun (event, _) -> params_well_formed t step event) t.events)

(* --- Rules --- *)

let guard_of t state step r =
  match r.guard with
  | Some g -> Symbolic.lower t.sym state (params_of step r.event) g
  | None -> Z3.Boolean.mk_true (ctx t)

let guard t state step id = guard_of t state step (find_rule t id)

(* The generated [step] tries an event's rules in order and takes the
   first whose guard holds, so a rule is selected when its guard holds and
   no earlier rule's does; it fires when the step's event is its event. *)
let none_earlier t state step r =
  let earlier =
    let rec take = function
      | [] -> []
      | r' :: rest -> if r'.rule.id = r.rule.id then [] else r' :: take rest
    in
    take (List.filter (fun r' -> r'.event = r.event) t.rules)
  in
  List.map (fun r' -> Z3.Boolean.mk_not (ctx t) (guard_of t state step r')) earlier

let selected t state step r =
  Z3.Boolean.mk_and (ctx t) (guard_of t state step r :: none_earlier t state step r)

let tried t state step id =
  let r = find_rule t id in
  Z3.Boolean.mk_and (ctx t) (event_is t step r.event :: none_earlier t state step r)

let fires_of t state step r =
  Z3.Boolean.mk_and (ctx t) [ event_is t step r.event; selected t state step r ]

let fires t state step id = fires_of t state step (find_rule t id)

(* If some guard of the event holds, the first such rule fires; so no
   rule firing means none of the event's guards holds. Also true when the
   spec handles no events at all, which keeps [trans] total. *)
let unhandled t state step =
  let ctx = ctx t in
  Z3.Boolean.mk_and ctx
    (List.map
       (fun (event, _) ->
         let no_guard =
           List.filter_map
             (fun r ->
               if r.event = event then Some (Z3.Boolean.mk_not ctx (guard_of t state step r))
               else None)
             t.rules
         in
         Z3.Boolean.mk_implies ctx (event_is t step event) (Z3.Boolean.mk_and ctx no_guard))
       t.events)

(* --- Held resources (ghost counters; see {!Symbolic.create}) --- *)

(* The counters after one command: acquiring takes a unit, releasing
   gives one back (never below none) and releasing all gives back every
   unit *)
let after_command t held (c : command_emit) =
  let ctx = ctx t in
  List.fold_left
    (fun held eff ->
      let r = resource_of_effect eff in
      if not (List.mem r (Symbolic.resources t.sym)) then held
      else
        let n = Symbolic.held held r in
        Symbolic.set_held held r
          (match eff with
          | Acquire _ -> Z3.Arithmetic.mk_add ctx [ n; int t 1 ]
          | Release _ ->
              Z3.Boolean.mk_ite ctx
                (Z3.Arithmetic.mk_gt ctx n (int t 0))
                (Z3.Arithmetic.mk_sub ctx [ n; int t 1 ])
                (int t 0)
          | Release_all _ -> int t 0))
    held
    (Symbolic.effects t.sym c.cmd_name)

let commands_of r =
  match r.outcome with Transition { commands; _ } -> commands | Reject _ | Ignore _ -> []

(* The counters of [state] once the rule's first [n] commands are emitted *)
let held_after t state r n =
  List.fold_left (after_command t) state (List.filteri (fun i _ -> i < n) (commands_of r))

let held_before t state id ~position resource =
  Symbolic.held (held_after t state (find_rule t id) position) resource

(* --- Temporal monitors (ghost Bools; see {!Symbolic.create}) --- *)

let any t zs = Z3.Boolean.mk_or (ctx t) zs
let bool t b = Z3.Boolean.mk_val (ctx t) b

(* The step of rule [r] from [state] to [next] does the occurrence. Only a
   transition does anything: a reject or ignore accepts nothing, emits
   nothing and leaves the status as it is. *)
let does t state r next occ =
  match r.outcome with
  | Reject _ | Ignore _ -> bool t false
  | Transition { commands; _ } -> (
      match occ with
      | Enters s ->
          Z3.Boolean.mk_and (ctx t)
            [
              Z3.Boolean.mk_not (ctx t) (Symbolic.in_state t.sym state s);
              Symbolic.in_state t.sym next s;
            ]
      | Accepts e -> bool t (r.event = e)
      | Emits c -> bool t (List.exists (fun (cmd : command_emit) -> cmd.cmd_name = c) commands))

let does_any t state r next occs = any t (List.map (does t state r next) occs)

(* An occurrence at the start of a lifecycle: the initial state enters its
   state *)
let starts_with t state occs =
  any t
    (List.map
       (function
         | Enters s -> Symbolic.in_state t.sym state s | Accepts _ | Emits _ -> bool t false)
       occs)

(* What a monitor records, at the start and after each step: for an
   absence, that the scope is open (P occurred, and R did not since); for
   a precedence, that P occurred *)
let monitor_start t state = function
  | Absence { after; until; _ } ->
      Z3.Boolean.mk_and (ctx t)
        [ starts_with t state after; Z3.Boolean.mk_not (ctx t) (starts_with t state until) ]
  | Precedence { only_after; _ } -> starts_with t state only_after

let monitor_after t state r next id = function
  | Absence { after; until; _ } ->
      Z3.Boolean.mk_and (ctx t)
        [
          Z3.Boolean.mk_not (ctx t) (does_any t state r next until);
          any t [ Symbolic.monitor state id; does_any t state r next after ];
        ]
  | Precedence { only_after; _ } ->
      any t [ Symbolic.monitor state id; does_any t state r next only_after ]

(* --- Attempts of correlated commands (ghost terms; see {!Symbolic.create}) --- *)

(* The tracked attempt after a transition of rule [r] from [state]: a
   reply that could answer it (one carrying its key, or one carrying no
   key) and that the rule applies settles it; an emission with its key
   makes it outstanding; and an emission while it stays outstanding
   supersedes it *)
let attempt_after t state step r (c : Symbolic.correlation) commands =
  let ctx = ctx t in
  let a = Symbolic.attempt state c.command in
  let answered =
    match List.assoc_opt r.event c.answers with
    | None -> bool t false
    | Some None -> bool t true
    | Some (Some p) -> Z3.Boolean.mk_eq ctx (List.assoc p (params_of step r.event)) a.tracked
  in
  let keys =
    List.filter_map
      (fun (cmd : command_emit) ->
        if cmd.cmd_name = c.command then
          Option.map
            (Symbolic.lower t.sym state (params_of step r.event))
            (List.nth_opt cmd.cmd_args c.key_position)
        else None)
      commands
  in
  let still = Z3.Boolean.mk_and ctx [ a.outstanding; Z3.Boolean.mk_not ctx answered ] in
  (* A rule that neither answers nor emits leaves the attempt as it is:
     the same terms, so that [trans] does not rewrite them *)
  if keys = [] && not (List.mem_assoc r.event c.answers) then a
  else
    {
      a with
      outstanding = any t (still :: List.map (fun k -> Z3.Boolean.mk_eq ctx k a.tracked) keys);
      superseded = Z3.Boolean.mk_and ctx [ still; any t [ a.superseded; bool t (keys <> []) ] ];
    }

let post_of t state step r =
  match r.outcome with
  | Transition { target; updates; commands } ->
      let next = Symbolic.update t.sym state (params_of step r.event) ~target updates in
      let next =
        List.fold_left
          (fun next (c : Symbolic.correlation) ->
            Symbolic.set_attempt next c.command (attempt_after t state step r c commands))
          next (Symbolic.correlations t.sym)
      in
      (* Ghost terms are not fields: no update writes them *)
      let held = held_after t state r (List.length commands) in
      let next =
        List.fold_left
          (fun next res -> Symbolic.set_held next res (Symbolic.held held res))
          next (Symbolic.resources t.sym)
      in
      List.fold_left
        (fun acc (id, pattern) ->
          Symbolic.set_monitor acc id (monitor_after t state r next id pattern))
        next (Symbolic.monitors t.sym)
  | Reject _ | Ignore _ -> state

let post t state step id = post_of t state step (find_rule t id)

type branch = { rule : rule option; fires : Z3.Expr.expr; post : Symbolic.state }

let branches t state step =
  List.map
    (fun (r : event_rule) ->
      { rule = Some r.rule; fires = fires_of t state step r; post = post_of t state step r })
    t.rules
  @ [ { rule = None; fires = unhandled t state step; post = state } ]

(* A reject, an ignore or an unhandled event leaves the state as it is: such a branch adds nothing
   reachable *)
let changes_state (b : branch) =
  match b.rule with
  | Some { kind = EventDriven { outcome = Transition _; _ }; _ } -> true
  | Some { kind = EventDriven { outcome = Reject _ | Ignore _; _ }; _ } | None -> false
  | Some { kind = Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _; _ } -> false

let moves ts ~field ~down st e =
  let ctx = Symbolic.context ts.sym in
  let moved (b : branch) =
    let before = Symbolic.field st field and after = Symbolic.field b.post field in
    Z3.Boolean.mk_and ctx
      [
        b.fires;
        (if down then Z3.Arithmetic.mk_lt ctx after before else Z3.Arithmetic.mk_gt ctx after before);
      ]
  in
  Z3.Boolean.mk_or ctx
    (List.filter_map
       (fun (b : branch) -> if changes_state b then Some (moved b) else None)
       (branches ts st e))

let transition_enabled t state step event =
  Z3.Boolean.mk_or (ctx t)
    (List.filter_map
       (fun r ->
         match r.outcome with
         | Transition _ when r.event = event -> Some (selected t state step r)
         | Transition _ | Reject _ | Ignore _ -> None)
       t.rules)

let can_transition t state step =
  Z3.Boolean.mk_or (ctx t)
    (List.map
       (fun (event, _) ->
         Z3.Boolean.mk_and (ctx t) [ event_is t step event; transition_enabled t state step event ])
       t.events)

let stuck t state =
  let step = fresh_step t ~tag:"any" in
  let ctx = ctx t in
  Z3.Boolean.mk_and ctx
    (List.map
       (fun (event, _) ->
         (* For every params, so the contracts at the calls the guards
            make with them are assumed under the quantifier *)
         let enabled = transition_enabled t state step event in
         let blocked =
           Z3.Boolean.mk_implies ctx
             (Z3.Boolean.mk_and ctx
                (params_well_formed t step event :: Symbolic.contracts t.sym [ enabled ]))
             (Z3.Boolean.mk_not ctx enabled)
         in
         match List.map snd (params_of step event) with
         | [] -> blocked
         | params ->
             Z3.Quantifier.expr_of_quantifier
               (Z3.Quantifier.mk_forall_const ctx params blocked None [] [] None None))
       t.events)

type exits = Always_some | Sink | Not_always

let exits t solver state step name =
  let sat extra =
    Z3.Solver.push solver;
    Symbolic.add t.sym solver extra;
    let r = Z3.Solver.check solver [] in
    Z3.Solver.pop solver 1;
    r
  in
  Symbolic.add t.sym solver [ Symbolic.in_state t.sym state name ];
  match sat [ stuck t state ] with
  | UNSATISFIABLE -> Always_some
  | SATISFIABLE | UNKNOWN -> (
      match sat [ well_formed t step; can_transition t state step ] with
      | UNSATISFIABLE -> Sink
      | SATISFIABLE | UNKNOWN -> Not_always)

let stuck_in t name st = Z3.Boolean.mk_and (ctx t) [ Symbolic.in_state t.sym st name; stuck t st ]

(* --- Emitted commands --- *)

type emission = {
  rule_id : string;
  command : string;
  position : int;
  args : Z3.Expr.expr list;
  emitted : Z3.Expr.expr;
}

let emissions_of t state step r =
  match r.outcome with
  | Transition { commands; _ } ->
      let fired = fires_of t state step r in
      List.mapi
        (fun position (c : command_emit) ->
          {
            rule_id = r.rule.id;
            command = c.cmd_name;
            position;
            args = List.map (Symbolic.lower t.sym state (params_of step r.event)) c.cmd_args;
            emitted = fired;
          })
        commands
  | Reject _ | Ignore _ -> []

let emissions t state step = List.concat_map (emissions_of t state step) t.rules

let emits t state step command =
  Z3.Boolean.mk_or (ctx t)
    (List.filter_map
       (fun e -> if e.command = command then Some e.emitted else None)
       (emissions t state step))

let emits_in t st step ~state commands =
  Z3.Boolean.mk_and (ctx t)
    [
      Symbolic.in_state t.sym st state;
      Z3.Boolean.mk_or (ctx t) (List.map (emits t st step) commands);
    ]

(* --- Temporal rules --- *)

let occurs t state step occs =
  any t
    (List.filter_map
       (fun r ->
         match r.outcome with
         | Reject _ | Ignore _ -> None
         | Transition _ ->
             Some
               (Z3.Boolean.mk_and (ctx t)
                  [ fires_of t state step r; does_any t state r (post_of t state step r) occs ]))
       t.rules)

(* A step that breaks the temporal rule: some rule fires and, for an
   absence, does Q in the open scope without ending it; for a precedence,
   does Q with P neither before nor in the step *)
let violates t state step id =
  let pattern =
    match List.assoc_opt id (Symbolic.monitors t.sym) with
    | Some p -> p
    | None ->
        invalid_arg ("Transition_system.violates: " ^ id ^ " is not a temporal rule of the spec")
  in
  let monitor = Symbolic.monitor state id in
  let not_ = Z3.Boolean.mk_not (ctx t) in
  any t
    (List.filter_map
       (fun r ->
         match r.outcome with
         | Reject _ | Ignore _ -> None
         | Transition _ ->
             let next = post_of t state step r in
             let does = does_any t state r next in
             let broken =
               match pattern with
               | Absence { never; until; _ } -> [ monitor; does never; not_ (does until) ]
               | Precedence { occurs; only_after } ->
                   [ does occurs; not_ monitor; not_ (does only_after) ]
             in
             Some (Z3.Boolean.mk_and (ctx t) (fires_of t state step r :: broken)))
       t.rules)

(* --- Stale replies --- *)

let applies_stale t state step ~command ~reply =
  let ctx = ctx t in
  match
    List.find_opt
      (fun (c : Symbolic.correlation) -> c.command = command)
      (Symbolic.correlations t.sym)
  with
  | None ->
      invalid_arg
        ("Transition_system: " ^ command
       ^ " has no correlation, and callers pass correlated commands")
  | Some c ->
      let a = Symbolic.attempt state command in
      let carries =
        match List.assoc_opt reply c.answers with
        | Some (Some p) -> [ Z3.Boolean.mk_eq ctx (List.assoc p (params_of step reply)) a.tracked ]
        | Some None | None -> []
      in
      Z3.Boolean.mk_and ctx
        ([ event_is t step reply; a.outstanding; a.superseded ]
        @ carries
        @ [ transition_enabled t state step reply ])

(* --- The transition system --- *)

let spec_init t state =
  Z3.Boolean.mk_and (ctx t)
    ((Symbolic.initial_declaration t.sym state :: Symbolic.empty_collections t.sym state)
    @ Symbolic.domain_axioms t.sym state
    @ List.map snd (Symbolic.invariants t.sym state)
    (* Nothing is held before the first step *)
    @ List.map
        (fun r -> Z3.Boolean.mk_eq (ctx t) (Symbolic.held state r) (int t 0))
        (Symbolic.resources t.sym)
    @ List.map
        (fun (id, pattern) ->
          Z3.Boolean.mk_eq (ctx t) (Symbolic.monitor state id) (monitor_start t state pattern))
        (Symbolic.monitors t.sym)
    (* No attempt is outstanding before the first step; the key tracked is
       any value *)
    @ List.concat_map
        (fun (c : Symbolic.correlation) ->
          let a = Symbolic.attempt state c.command in
          [ Z3.Boolean.mk_not (ctx t) a.outstanding; Z3.Boolean.mk_not (ctx t) a.superseded ])
        (Symbolic.correlations t.sym))

let init t state = match t.initial with Some init -> init state | None -> spec_init t state

let trans t state step next =
  let ctx = ctx t in
  (* Only Transition rules can change the state, and their [fires_of]
     predicates are mutually exclusive. Encode each state term's next
     value once as an ITE over only the transitions that actually write
     that term; every other outcome (Reject, Ignore, unhandled) falls
     through to the pre-state term. *)
  let transitions =
    List.filter_map
      (fun r ->
        match r.outcome with
        | Transition _ -> Some (fires_of t state step r, Symbolic.terms (post_of t state step r))
        | Reject _ | Ignore _ -> None)
      t.rules
  in
  let prev_terms = Symbolic.terms state in
  let next_terms = Symbolic.terms next in
  let term_eqs =
    List.mapi
      (fun idx (prev_z, next_z) ->
        let rhs =
          List.fold_right
            (fun (f, post_terms) acc ->
              let post_z = List.nth post_terms idx in
              if Z3.Expr.equal post_z prev_z then acc else Z3.Boolean.mk_ite ctx f post_z acc)
            transitions prev_z
        in
        Z3.Boolean.mk_eq ctx next_z rhs)
      (List.combine prev_terms next_terms)
  in
  Z3.Boolean.mk_and ctx (well_formed t step :: term_eqs)

(* --- Reading paths --- *)

(* The keys a rule's updates can write into each collection field *)
let rec written_keys = function
  | Call (("add" | "remove"), [ s; k ]) -> written_keys s @ [ k ]
  | Call (("put" | "set_status"), [ m; k; _ ]) -> written_keys m @ [ k ]
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      []

let eval model z =
  match Z3.Model.eval model z true with
  | Some v -> v
  | None ->
      invalid_arg "Transition_system.eval: Z3 completes models, so evaluation always yields a value"

let is_true model z = Z3.Boolean.is_true (eval model z)

(* Collections start empty, so they only ever hold keys some fired rule's
   updates wrote *)
let candidate_keys t model fired name =
  List.concat_map
    (fun (s, e, r) ->
      match r with
      | Some { event; outcome = Transition { updates; _ }; _ } ->
          List.concat_map
            (fun (f, rhs) ->
              if f = name then
                List.map
                  (fun k -> eval model (Symbolic.lower t.sym s (params_of e event) k))
                  (written_keys rhs)
              else [])
            updates
      | Some { outcome = Reject _ | Ignore _; _ } | None -> [])
    fired
  |> List.sort_uniq (fun a b -> compare (Z3.Expr.to_string a) (Z3.Expr.to_string b))

(* A Set or Map argument is a field passed whole (emit arguments are
   values or Int arithmetic): it is read like the field, at its
   candidate keys *)
let read_emission t model ~candidates pre (r : event_rule) (em : emission) : Ears.Finding.emitted =
  let spec = Symbolic.spec t.sym in
  let fields =
    match find_signature em.command spec.commands with
    | Some s -> s.sig_params
    | None ->
        invalid_arg
          ("Transition_system.read_emission: " ^ em.command
         ^ " is emitted but not declared; the type checker guarantees every emitted command is \
            declared")
  in
  let sources =
    match r.outcome with
    | Transition { commands; _ } -> (List.nth commands em.position).cmd_args
    | Reject _ | Ignore _ -> []
  in
  let read i (name, ty) z =
    let whole_field =
      match List.nth_opt sources i with
      | Some (Var f) when List.mem_assoc f spec.fields -> Some f
      | Some
          ( Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
          | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ )
      | None ->
          None
    in
    let value =
      match (ty, whole_field) with
      | (TSet _ | TMap _), Some f ->
          Symbolic.read_field t.sym model pre ~candidates:(candidates f) (f, ty)
      | (TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _), _ ->
          Symbolic.read_value t.sym model ty z
    in
    (name, value)
  in
  {
    command = em.command;
    args = List.mapi (fun i (f, z) -> read i f z) (List.combine fields em.args);
  }

(* The expressions the rules of [event] evaluate *)
let event_exprs t event =
  List.concat_map
    (fun r ->
      if r.event <> event then []
      else
        Option.to_list r.guard
        @
        match r.outcome with
        | Transition { updates; commands; _ } ->
            List.map snd updates @ List.concat_map (fun (c : command_emit) -> c.cmd_args) commands
        | Reject _ | Ignore _ -> [])
    t.rules

(* The pure-function calls the rules of the event make (outside
   quantifiers, whose bound names have no value here), with the values
   the model gives their arguments and results *)
let read_calls t model s e event : Ears.Finding.call list =
  let spec = Symbolic.spec t.sym in
  let params = params_of e event in
  let free = List.map fst spec.fields @ List.map fst params @ spec.states in
  let exprs = event_exprs t event in
  let value ty x = Symbolic.read_value t.sym model ty (Symbolic.lower t.sym s params x) in
  List.fold_left (fun acc x -> fn_calls_in ~is_fn:(is_fn spec) acc x) [] exprs
  |> List.filter_map (function
    | Call (fn, args) as call
      when List.for_all (fun v -> List.mem v free || is_config spec v) (expr_vars [] call) -> (
        match find_fn fn spec with
        | Some f ->
            Some
              {
                Ears.Finding.fn;
                args = List.map2 (fun (_, ty) a -> value ty a) f.fn_params args;
                result = value f.fn_result call;
              }
        | None -> None)
    | Call _ | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
    | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ ->
        None)
  |> List.fold_left (fun acc c -> if List.mem c acc then acc else acc @ [ c ]) []

let read_step t model ~candidates ~read_state (s, e, r) next : Ears.Finding.step =
  let event, declared =
    match List.find_opt (fun (ev, _) -> is_true model (event_is t e ev)) t.events with
    | Some ev -> ev
    | None ->
        invalid_arg "Transition_system.read_step: a well-formed step selects exactly one event"
  in
  let params =
    List.map
      (fun (p, ty) -> (p, Symbolic.read_value t.sym model ty (List.assoc p (params_of e event))))
      declared
  in
  let outcome, commands =
    match r with
    | None -> (Ears.Finding.Unhandled, [])
    | Some { rule; outcome = Reject _; _ } -> (Rejected rule.id, [])
    | Some { rule; outcome = Ignore _; _ } -> (Ignored rule.id, [])
    | Some ({ rule; outcome = Transition _; _ } as r) ->
        ( Transitioned rule.id,
          List.map (read_emission t model ~candidates s r) (emissions_of t s e r) )
  in
  {
    event;
    params;
    outcome;
    commands;
    calls = read_calls t model s e event;
    state = read_state next;
  }

let read_path t model ~states ~steps : Ears.Finding.counterexample =
  let initial, nexts =
    match states with
    | s0 :: rest when List.length rest = List.length steps -> (s0, rest)
    | _ ->
        invalid_arg
          "Transition_system.read_path: a path has a state before each step and one after the last"
  in
  (* Each step's pre-state: the initial state, then all but the last *)
  let pres = List.filteri (fun i _ -> i < List.length steps) (initial :: nexts) in
  let fired =
    List.map2
      (fun s e -> (s, e, List.find_opt (fun r -> is_true model (fires_of t s e r)) t.rules))
      pres steps
  in
  let candidates = candidate_keys t model fired in
  let read_state s = Symbolic.read_state t.sym model s ~candidates in
  {
    config = Symbolic.read_configs t.sym model initial;
    initial = read_state initial;
    steps = List.map2 (read_step t model ~candidates ~read_state) fired nexts;
  }
