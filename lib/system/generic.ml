open Ears
open Ast
module S = System_ast
module P = Product

let conj = function
  | [] -> BoolLit true
  | e :: es -> List.fold_left (fun acc x -> BinOp (And, acc, x)) e es

let implies a b = BinOp (Or, Not a, b)

(* The event rules of a member spec for one event, in order *)
let member_rules (c : P.component) event =
  List.filter_map
    (fun (r : Ast.rule) ->
      match r.kind with
      | EventDriven { event = e; guard; outcome; _ } when e = event -> Some (r.id, guard, outcome)
      | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    c.spec.rules

let params_of (c : P.component) event =
  match find_signature event c.spec.events with
  | Some s -> List.map fst s.sig_params
  | None ->
      invalid_arg
        ("Generic.params_of: " ^ event
       ^ " is not declared; the type checker guarantees every member event is declared")

(* What one step of a member does in the product: a member rule fires
   when its guard holds and no earlier rule's for the event does (the
   generated [step]'s order). [env] names the event's params and, for a
   member being created, the fields its creation sets. *)
type choice = { label : string option; condition : expr list; updates : (string * expr) list }

let updates_of (c : P.component) ~env target updates =
  let name = P.name c in
  (match target with
    | Goto s -> [ (P.field name state_field, EnumLit (P.state_enum c, s)) ]
    | Stay -> [])
  @ List.map (fun (f, rhs) -> (P.field name f, P.rename c ~env rhs)) updates

(* The member's rules for [event] that accept it: a transition, or an
   ignore (which accepts it and changes nothing) *)
let accepting (c : P.component) ~env event =
  let rules = member_rules c event in
  let guard g = match g with Some g -> P.rename c ~env g | None -> BoolLit true in
  let rec go earlier = function
    | [] -> []
    | (id, g, outcome) :: rest ->
        let condition = guard g :: List.map (fun g' -> Not (guard g')) earlier in
        let label = Some (P.name c ^ ":" ^ id) in
        let here =
          match outcome with
          | Transition { target; updates; _ } ->
              [ { label; condition; updates = updates_of c ~env target updates } ]
          | Ignore _ -> [ { label; condition; updates = [] } ]
          | Reject _ -> []
        in
        here @ go (earlier @ [ g ]) rest
  in
  go [] rules

let call_env (c : P.component) event args = List.combine (params_of c event) args

(* A member as a creation starts it, by field: the rule's values, else the
   creation defaults the generated code uses; and whether its spec's
   initial conditions and range types accept that start, the check the
   member's [create] makes at runtime *)
let creation (c : P.component) values =
  let inputs = creation_inputs c.spec in
  let start =
    values
    @ List.filter_map
        (fun (f, ty) ->
          if List.mem_assoc f values then None
          else Option.map (fun d -> (f, P.rename c ~env:[] d)) (creation_default c.spec f ty))
        inputs
  in
  let ranges =
    List.concat_map
      (fun (f, ty) ->
        match (range_of ty, List.assoc_opt f start) with
        | Some { lo; hi }, Some v ->
            Option.to_list (Option.map (fun l -> BinOp (Lte, IntLit l, v)) lo)
            @ Option.to_list (Option.map (fun h -> BinOp (Lte, v, IntLit h)) hi)
        | Some _, None | None, _ -> [])
      inputs
  in
  let accepted =
    conj (List.map (fun (_, e) -> P.rename c ~env:start e) (initial_conditions c.spec) @ ranges)
  in
  (start, accepted)

(* A creation needs the member absent and its parent present *)
let absent (product : P.t) (c : P.component) =
  Not (Var (P.present (P.name c)))
  :: (match P.parent product c with Some (p, _) -> [ Var (P.present (P.name p)) ] | None -> [])

(* The ghost flag a refused creation of [comp] by [rule] raises *)
let refused ~rule comp = Printf.sprintf "%s#refuses %s" rule comp

(* The choices of one target of a system rule *)
let choices (product : P.t) (t : Check.target) =
  match t with
  | Stepped { comp; event; args } ->
      let c = P.component product comp in
      let here = if P.is_population c then [ Var (P.present comp) ] else [] in
      List.map
        (fun ch -> { ch with condition = here @ ch.condition })
        (accepting c ~env:(call_env c event args) event)
  | Stepped_every { comp; event; args } ->
      let c = P.component product comp in
      { label = None; condition = [ Not (Var (P.present comp)) ]; updates = [] }
      :: List.map
           (fun ch -> { ch with condition = Var (P.present comp) :: ch.condition })
           (accepting c ~env:(call_env c event args) event)
  | Created { comp; values; step } -> (
      let c = P.component product comp in
      let start, accepted = creation c values in
      let absent = absent product c @ [ accepted ] in
      let created =
        (P.present comp, BoolLit true) :: List.map (fun (f, v) -> (P.field comp f, v)) start
      in
      match step with
      | None -> [ { label = None; condition = absent; updates = created } ]
      | Some (event, args) ->
          (* The step reads the member as its creation leaves it *)
          let env = call_env c event args @ start in
          List.map
            (fun ch ->
              {
                ch with
                condition = absent @ ch.condition;
                updates =
                  ch.updates @ List.filter (fun (f, _) -> not (List.mem_assoc f ch.updates)) created;
              })
            (accepting c ~env event))

let product_choices product targets =
  List.fold_left
    (fun acc t ->
      List.concat_map
        (fun so_far ->
          List.map
            (fun ch ->
              {
                label =
                  (match (so_far.label, ch.label) with
                  | Some a, Some b -> Some (a ^ ", " ^ b)
                  | a, None -> a
                  | None, b -> b);
                condition = so_far.condition @ ch.condition;
                updates = so_far.updates @ ch.updates;
              })
            (choices product t))
        acc)
    [ { label = None; condition = []; updates = [] } ]
    targets

let transition updates = Transition { target = Stay; updates; commands = [] }

(* The members a rule creates, with the values it gives them *)
let creations (r : Check.rule) =
  List.filter_map
    (function
      | Check.Created { comp; values; _ } -> Some (comp, values)
      | Check.Stepped _ | Check.Stepped_every _ -> None)
    r.targets

(* The product rules of one system event: a rule is selected by the
   first guard (without its [all] conditions) that holds; it then fires
   if its acceptance and every target's step accept *)
let system_rules (product : P.t) (rules : Check.rule list) event =
  let of_event = List.filter (fun (r : Check.rule) -> r.source.event = event) rules in
  let rec go earlier = function
    | [] -> []
    | (r : Check.rule) :: rest ->
        let here =
          if not (S.changes_state r.source) then []
          else
            let addressed =
              List.map (fun (pop, k) -> BinOp (Eq, Var (P.key pop), k)) r.addressing
            in
            let selected = r.selection @ List.map (fun sel -> Not (conj sel)) earlier in
            List.map
              (fun ch ->
                {
                  id =
                    (match ch.label with
                    | Some l -> Printf.sprintf "%s (%s)" r.source.id l
                    | None -> r.source.id);
                  line = r.source.line;
                  critical = false;
                  kind =
                    EventDriven
                      {
                        event;
                        params = [];
                        guard =
                          Some
                            (conj (addressed @ selected @ List.map snd r.acceptance @ ch.condition));
                        otherwise = false;
                        outcome = transition ch.updates;
                      };
                })
              (product_choices product r.targets)
            @ List.map
                (fun (comp, values) ->
                  let c = P.component product comp in
                  {
                    id = Printf.sprintf "%s (create %s refused)" r.source.id comp;
                    line = r.source.line;
                    critical = false;
                    kind =
                      EventDriven
                        {
                          event;
                          params = [];
                          guard =
                            Some
                              (conj
                                 (addressed @ selected @ List.map snd r.acceptance
                                @ absent product c
                                 @ [ Not (snd (creation c values)) ]));
                          otherwise = false;
                          outcome = transition [ (refused ~rule:r.source.id comp, BoolLit true) ];
                        };
                  })
                (creations r)
        in
        here @ go (if r.selectable then earlier @ [ r.selection ] else earlier) rest
  in
  go [] of_event

(* A member's own events, delivered to it alone: its rules, guarded by its
   presence *)
let own_rules (product : P.t) (c : P.component) =
  let name = P.name c in
  let here = if P.is_population c then [ Var (P.present name) ] else [] in
  List.concat_map
    (fun (s : signature) ->
      List.map
        (fun (id, guard, outcome) ->
          let guard = here @ Option.to_list (Option.map (P.rename c ~env:[]) guard) in
          {
            id = name ^ ":" ^ id;
            line = c.decl.comp_line;
            critical = false;
            kind =
              EventDriven
                {
                  event = P.own_event name s.sig_name;
                  params = [];
                  guard = Some (conj guard);
                  otherwise = false;
                  outcome =
                    (match outcome with
                    | Transition { target; updates; _ } ->
                        transition (updates_of c ~env:[] target updates)
                    | Reject reason -> Reject reason
                    | Ignore reason -> Ignore reason);
                };
          })
        (member_rules c s.sig_name))
    (P.own_events product c)

(* Two instances of one population have different keys; keys never
   change *)
let distinct_keys (product : P.t) =
  let rec pairs = function
    | [] -> []
    | (c : P.component) :: rest ->
        List.filter_map
          (fun (d : P.component) ->
            if P.is_population c && P.origin d = P.origin c then
              Some (Not (BinOp (Eq, Var (P.key (P.name c)), Var (P.key (P.name d)))))
            else None)
          rest
        @ pairs rest
  in
  pairs product.components

(* Every component starts in a valid initial state of its spec; no member
   of a population exists yet *)
let initial (product : P.t) =
  conj
    (List.concat_map
       (fun (c : P.component) ->
         P.in_state c c.spec.initial.init_state
         :: List.map (fun (_, e) -> P.rename c ~env:[] e) (initial_conditions c.spec)
         @ if P.is_population c then [ Not (Var (P.present (P.name c))) ] else [])
       product.components
    @ distinct_keys product)

(* Two product rules of one event may share a source rule and a label (a
   creation without a step, in two instances): the engines name a rule by
   its ID, so each gets its own *)
let distinct_ids rules =
  let seen = Hashtbl.create 64 in
  List.map
    (fun (r : Ast.rule) ->
      let n = Option.value (Hashtbl.find_opt seen r.id) ~default:0 in
      Hashtbl.replace seen r.id (n + 1);
      if n = 0 then r else { r with id = Printf.sprintf "%s [%d]" r.id (n + 1) })
    rules

let spec_of (product : P.t) (groups : Check.rule list list) =
  let rules =
    List.concat_map (own_rules product) product.components
    @ List.concat_map
        (fun (e : S.event) ->
          List.concat_map (fun group -> system_rules product group e.ev_name) groups)
        product.system.events
  in
  let flags =
    List.sort_uniq compare
      (List.concat_map
         (fun (r : Check.rule) ->
           List.map (fun (comp, _) -> refused ~rule:r.source.id comp) (creations r))
         (List.concat groups))
  in
  {
    product.base with
    fields = product.base.fields @ List.map (fun f -> (f, TBool)) flags;
    initial =
      {
        init_state = "Running";
        init_where = Some (conj (initial product :: List.map (fun f -> Not (Var f)) flags));
        init_line = 0;
      };
    rules = distinct_ids rules;
  }

(* The generic product: the singletons, one member of each population
   (with its parent), and the system's and the members' own rules *)
let spec (checked : Check.checked) = spec_of checked.product [ checked.rules ]

(* --- What is proved --- *)

type property =
  | Invariant of Check.invariant
  | Parent_link of { child : string; parent : string; via : string }
  | Broadcast_handled of { rule : S.rule; comp : string; event : string; state : string }
  | Creation_accepted of { rule : S.rule; comp : string }

let property_id = function
  | Invariant i -> i.inv.inv_id
  | Parent_link { child; via; _ } -> Printf.sprintf "%s.%s" child via
  | Broadcast_handled { rule; _ } | Creation_accepted { rule; _ } -> rule.id

(* The property, over the product: it holds of the member when the member
   exists *)
let holds (product : P.t) = function
  | Invariant i -> (
      match i.inv.head with
      | Whole -> i.holds
      | Members _ -> implies (Var (P.present i.pop)) i.holds)
  | Parent_link { child; parent; via } ->
      implies (Var (P.present child)) (BinOp (Eq, Var (P.field child via), Var (P.key parent)))
  | Broadcast_handled { comp; state; _ } ->
      implies (Var (P.present comp)) (Not (P.in_state (P.component product comp) state))
  | Creation_accepted { rule; comp } -> Not (Var (refused ~rule:rule.id comp))

(* The states of a member where no rule for [event] can fire, by
   [guard_states_in]: a sound subset of the states that do not handle it *)
let unhandled_states (c : P.component) event =
  let handled =
    List.concat_map
      (fun (_, guard, _) -> guard_states_in ~states:c.spec.states guard)
      (member_rules c event)
  in
  List.filter (fun st -> not (List.mem st handled)) c.spec.states

(* For each [step every] of a rule, the member states it cannot step *)
let broadcasts (product : P.t) (r : Check.rule) =
  List.concat_map
    (function
      | Check.Stepped_every { comp; event; _ } ->
          List.map
            (fun state -> Broadcast_handled { rule = r.source; comp; event; state })
            (unhandled_states (P.component product comp) event)
      | Check.Stepped _ | Check.Created _ -> [])
    r.targets

let properties (checked : Check.checked) =
  List.filter_map
    (fun (i : Check.invariant) ->
      match i.shape with One | Aggregate _ -> Some (Invariant i) | Two | Cap _ -> None)
    checked.invariants
  @ List.filter_map
      (fun (c : P.component) ->
        Option.map
          (fun ((p : P.component), via) -> Parent_link { child = P.name c; parent = P.name p; via })
          (P.parent checked.product c))
      checked.product.components
  @ List.concat_map (broadcasts checked.product) checked.rules
  @ List.concat_map
      (fun (r : Check.rule) ->
        List.map (fun (comp, _) -> Creation_accepted { rule = r.source; comp }) (creations r))
      checked.rules

let is_guarantee = function
  | Invariant _ | Parent_link _ -> true
  | Broadcast_handled _ | Creation_accepted _ -> false

(* Lemmas that may help: each member's own invariants, for a member that
   exists; that a member not created yet is still in its initial state;
   and that a member's parent exists *)
let lemmas (product : P.t) =
  List.concat_map
    (fun (c : P.component) ->
      let exists e = if P.is_population c then implies (Var (P.present (P.name c))) e else e in
      (if P.is_population c then
         [
           implies
             (Not (Var (P.present (P.name c))))
             (conj
                (P.in_state c c.spec.initial.init_state
                :: List.map (fun (_, e) -> P.rename c ~env:[] e) (initial_conditions c.spec)));
         ]
       else [])
      @ List.filter_map
          (fun (r : Ast.rule) ->
            match r.kind with
            | Ubiquitous { predicate; _ } -> Some (exists (P.rename c ~env:[] predicate))
            | StateDriven { state; predicate; _ } ->
                Some (exists (implies (P.in_state c state) (P.rename c ~env:[] predicate)))
            | StateForbidEmit _ | Temporal _ | EventDriven _ -> None)
          c.spec.rules
      @
      match P.parent product c with
      | Some (p, _) -> [ implies (Var (P.present (P.name c))) (Var (P.present (P.name p))) ]
      | None -> [])
    product.components
  @ distinct_keys product
