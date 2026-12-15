(* State payloads: the fields a state declares, and the spec transformations that read them. *)

open Ast_core

(* The fields a state declares in its payload, in declaration order; none
   for a state without one *)
let payload_of (spec : spec) state =
  match List.assoc_opt state spec.payloads with Some fs -> fs | None -> []

let has_payloads (spec : spec) = spec.payloads <> []

(* The field is declared in some state's payload, not in the entity *)
let is_payload_field (spec : spec) name =
  List.exists (fun (_, fs) -> List.mem_assoc name fs) spec.payloads

(* The states whose payload declares the field, in declaration order *)
let field_states (spec : spec) name =
  List.filter (fun s -> List.mem_assoc name (payload_of spec s)) spec.states

(* Where a field exists: [None] in every state (the status and the
   entity's fields), or [Some states] for a payload field *)
let field_scope (spec : spec) name =
  if is_payload_field spec name then Some (field_states spec name) else None

(* The field exists in the state *)
let field_exists_in (spec : spec) ~state name =
  match field_scope spec name with None -> true | Some states -> List.mem state states

(* The fields a state holds, in [fields] order: the status, the entity's
   fields and the state's payload *)
let fields_in (spec : spec) state =
  List.filter (fun (f, _) -> field_exists_in spec ~state f) spec.fields

(* The fields shared by every state: the status and the entity's fields *)
let entity_fields (spec : spec) =
  List.filter (fun (f, _) -> not (is_payload_field spec f)) spec.fields

(* Each payload field once, at its first declaration *)
let payload_fields (spec_payloads : (string * (string * ty) list) list) =
  List.fold_left
    (fun acc (_, fs) ->
      List.fold_left
        (fun acc (f, t) -> if List.mem_assoc f acc then acc else acc @ [ (f, t) ])
        acc fs)
    [] spec_payloads

(* The flat field list of a spec: the status, the entity's fields, then
   each payload field at its first declaration (a payload field that
   clashes with an entity field is listed twice, for the type checker to
   report) *)
let flatten_fields ~entity payloads =
  ((state_field, TState "State") :: entity) @ payload_fields payloads

(* The state a rule's guard pins the status to: a top-level conjunct
   [status == S] (or [S == status]). A rule pinned to [S] fires only in
   [S], so it may read [S]'s payload. *)
let rec pinned_state_in ~states = function
  | BinOp (Eq, Var v, (Var s | StateLit s)) when v = state_field && List.mem s states -> Some s
  | BinOp (Eq, (Var s | StateLit s), Var v) when v = state_field && List.mem s states -> Some s
  | BinOp (And, l, r) -> (
      match pinned_state_in ~states l with Some s -> Some s | None -> pinned_state_in ~states r)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

let pinned_state (spec : spec) = pinned_state_in ~states:spec.states
let guard_pinned_state (spec : spec) guard = Option.bind guard (pinned_state spec)
let find_enum name (spec : spec) = List.find_opt (fun e -> e.enum_name = name) spec.enums

(* The values of a declared enum *)
let enum_values (spec : spec) name =
  match find_enum name spec with
  | Some e -> e.enum_values
  | None ->
      invalid_arg
        ("Ast.enum_values: undeclared enum " ^ name ^ " (an enum type is declared in the spec)")

(* Rebuild an expression bottom-up, applying [f] to each node *)
let uses_var name e = exists_expr (fun x -> x = Var name) e

let calls e =
  List.rev
    (fold_expr (fun acc x -> match call_of x with Some (fn, _) -> fn :: acc | None -> acc) [] e)

let int_literals e =
  List.rev
    (fold_expr (fun acc x -> match int_literal x with Some n -> n :: acc | None -> acc) [] e)

let rec map_expr f e =
  let go = map_expr f in
  f
    (match e with
    | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ -> e
    | Quant (q, v, en, body) -> Quant (q, v, en, go body)
    | BinOp (op, l, r) -> BinOp (op, go l, go r)
    | Not a -> Not (go a)
    | In (a, b) -> In (go a, go b)
    | Index (a, b) -> Index (go a, go b)
    | FieldAccess (b, fld) -> FieldAccess (go b, fld)
    | Call (fn, args) -> Call (fn, List.map go args))

(* Apply [expr] to every expression and [ty] to every declared type *)
let map_spec ~(expr : expr -> expr) ~(ty : ty -> ty) (spec : spec) : spec =
  let signature s = { s with sig_params = List.map (fun (p, t) -> (p, ty t)) s.sig_params } in
  let outcome = function
    | Transition { target; updates; commands } ->
        Transition
          {
            target;
            updates = List.map (fun (f, rhs) -> (f, expr rhs)) updates;
            commands = List.map (fun c -> { c with cmd_args = List.map expr c.cmd_args }) commands;
          }
    | (Reject _ | Ignore _) as o -> o
  in
  let kind = function
    | Ubiquitous r -> Ubiquitous { r with predicate = expr r.predicate }
    | StateDriven r -> StateDriven { r with predicate = expr r.predicate }
    | (StateForbidEmit _ | Temporal _) as k -> k
    | EventDriven r ->
        EventDriven
          {
            r with
            params = List.map (fun (p, t) -> (p, Option.map ty t)) r.params;
            guard = Option.map expr r.guard;
            outcome = outcome r.outcome;
          }
  in
  {
    spec with
    consts =
      List.map
        (fun c -> { c with const_ty = ty c.const_ty; const_value = expr c.const_value })
        spec.consts;
    configs =
      List.map
        (fun c ->
          { c with config_ty = ty c.config_ty; config_where = Option.map expr c.config_where })
        spec.configs;
    initial = { spec.initial with init_where = Option.map expr spec.initial.init_where };
    fields = List.map (fun (f, t) -> (f, ty t)) spec.fields;
    payloads = List.map (fun (s, fs) -> (s, List.map (fun (f, t) -> (f, ty t)) fs)) spec.payloads;
    events = List.map signature spec.events;
    commands = List.map signature spec.commands;
    predicates =
      List.map
        (fun p ->
          {
            p with
            pred_params = List.map (fun (x, t) -> (x, ty t)) p.pred_params;
            pred_body = expr p.pred_body;
          })
        spec.predicates;
    fns =
      List.map
        (fun f ->
          {
            f with
            fn_params = List.map (fun (x, t) -> (x, ty t)) f.fn_params;
            fn_result = ty f.fn_result;
            fn_requires = List.map expr f.fn_requires;
            fn_ensures = List.map expr f.fn_ensures;
          })
        spec.fns;
    rules = List.map (fun r -> { r with kind = kind r.kind }) spec.rules;
  }

let find_type name (spec : spec) =
  List.find_opt (fun d -> d.type_named.named_name = name) spec.types

(* The parser reads [Slot] in a type, and [Slot::A] in an expression, as
   a sub-machine reference; this resolves the names of declared enums and
   types. Import aliases, enum names and type names are distinct (the type
   checker reports a clash), so nothing else is affected. A type's base is
   resolved too, for the type checker to report a base that is not Int or
   String. *)
let resolve_type_names (spec : spec) : spec =
  let is_enum name = Option.is_some (find_enum name spec) in
  let rec ty = function
    | TRef name when is_enum name -> TEnum name
    | TRef name as t -> (
        match find_type name spec with Some d -> TNamed d.type_named | None -> t)
    | TSet t -> TSet (ty t)
    | TMap (k, v) -> TMap (ty k, ty v)
    | (TInt | TBool | TString | TState _ | TEnum _ | TNamed _) as t -> t
  in
  let spec =
    {
      spec with
      types =
        List.map
          (fun d ->
            let base =
              match d.type_named.named_base with
              (* A named type as a base stays a reference, for the type
                 checker to report *)
              | TRef _ as t -> t
              | (TInt | TBool | TString | TState _ | TSet _ | TMap _ | TEnum _ | TNamed _) as t ->
                  ty t
            in
            { d with type_named = { d.type_named with named_base = base } })
          spec.types;
      records =
        List.map
          (fun r -> { r with record_fields = List.map (fun (f, t) -> (f, ty t)) r.record_fields })
          spec.records;
    }
  in
  let expr =
    map_expr (function
      | QualState (name, value) when is_enum name -> EnumLit (name, value)
      | ( Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
        | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
          e)
  in
  map_spec ~expr ~ty spec

(* The enum is declared in both specs, with the same values in the same
   order *)
let enum_alike (a : spec) (b : spec) name =
  match (find_enum name a, find_enum name b) with
  | Some x, Some y -> x.enum_values = y.enum_values
  | Some _, None | None, Some _ | None, None -> false

(* A type of spec [a] and one of spec [b] have the same values. A
   state-typed value is a state name, whichever spec declares it; an enum
   must be declared alike in both. *)
let rec same_ty (a : spec) (b : spec) ta tb =
  match (ta, tb) with
  | TState _, TState _ -> true
  | TEnum x, TEnum y -> x = y && enum_alike a b x
  | TSet x, TSet y -> same_ty a b x y
  | TMap (k, v), TMap (k', v') -> same_ty a b k k' && same_ty a b v v'
  | TRef x, TRef y -> x = y
  | TNamed x, TNamed y -> x = y
  | TInt, TInt | TBool, TBool | TString, TString -> true
  | (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TSet _ | TMap _ | TNamed _), _ -> false

(* A value of type [ta] of spec [a] is stored as one of type [tb] of spec
   [b] is: the same type once named types are erased. A record persisted
   under one reads back under the other (a narrower range aside). *)
let same_representation (a : spec) (b : spec) ta tb = same_ty a b (erase ta) (erase tb)

let terminal_states (spec : spec) =
  match spec.terminal with Some t -> t.terminal_states | None -> []

let find_signature name sigs = List.find_opt (fun s -> s.sig_name = name) sigs

(* A declaration as spec text, such as "Fund(amount: Int)" *)
let string_of_signature s =
  match s.sig_params with
  | [] -> s.sig_name
  | ps ->
      Printf.sprintf "%s(%s)" s.sig_name
        (String.concat ", " (List.map (fun (p, ty) -> p ^ ": " ^ string_of_ty ty) ps))

(* The events declared to answer a command; none when it declares no replies *)
let replies_of (spec : spec) command =
  match List.find_opt (fun r -> r.request = command) spec.replies with
  | Some r -> r.reply_events
  | None -> []

(* The field a command's replies are correlated by, if it declares one *)
let correlation_of (spec : spec) command =
  Option.bind (List.find_opt (fun r -> r.request = command) spec.replies) (fun r -> r.correlation)

(* The commands whose replies are correlated, with the key field *)
let correlated (spec : spec) =
  List.filter_map (fun r -> Option.map (fun k -> (r, k)) r.correlation) spec.replies

(* The param a reply carries the key of a correlated command in: its first
   param, when it has the key's type. [None]: the reply carries no key, so
   an answer to an earlier attempt cannot be told from one to the current
   attempt. *)
let correlation_param (spec : spec) ~key ~reply =
  match (List.assoc_opt key spec.fields, find_signature reply spec.events) with
  | Some key_ty, Some { sig_params = (p, ty) :: _; _ } when ty = key_ty -> Some p
  | Some _, Some _ | None, _ | _, None -> None

(* The resource effects a command declares, in order; none when it
   declares none *)
let effects_of (spec : spec) command =
  match List.find_opt (fun o -> o.effect_command = command) spec.obligations with
  | Some o -> o.effects
  | None -> []

(* The commands declared with the role, in declaration order *)
let commands_with (spec : spec) role =
  List.filter_map (fun (c, r) -> if r = role then Some c else None) spec.roles

(* The resources some command acquires or releases, in first-occurrence
   order *)
let resources (spec : spec) =
  List.fold_left
    (fun acc r -> if List.mem r acc then acc else acc @ [ r ])
    []
    (List.concat_map (fun o -> List.map resource_of_effect o.effects) spec.obligations)

(* The fields [create] takes: every field but the status, the collections
   that start empty, and the fields of other states than the initial one *)
let creation_inputs (spec : spec) =
  List.filter
    (fun (f, t) ->
      f <> state_field
      && (not (starts_empty t))
      && ((not (is_payload_field spec f))
         || List.mem_assoc f (payload_of spec spec.initial.init_state)))
    spec.fields

(* The literal the initial predicate pins [fname] to, read off its
   top-level conjuncts *)
let pinned_literal (spec : spec) fname =
  let rec pinned = function
    | BinOp (And, l, r) -> ( match pinned l with Some v -> Some v | None -> pinned r)
    | BinOp (Eq, Var f, ((IntLit _ | BoolLit _ | StringLit _) as v))
    | BinOp (Eq, ((IntLit _ | BoolLit _ | StringLit _) as v), Var f)
      when f = fname ->
        Some v
    | Var f when f = fname -> Some (BoolLit true)
    | Not (Var f) when f = fname -> Some (BoolLit false)
    | BinOp _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Var _
    | Quant _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
        None
  in
  Option.bind spec.initial.init_where pinned

let rec zero (spec : spec) = function
  | TInt -> Some (IntLit 0)
  | TBool -> Some (BoolLit false)
  | TString | TRef _ -> Some (StringLit "")
  | TState _ -> Some (StateLit spec.initial.init_state)
  | TEnum en -> (
      match List.find_opt (fun e -> e.enum_name = en) spec.enums with
      | Some e -> Some (EnumLit (en, List.hd e.enum_values))
      | None -> Some (StringLit ""))
  | TNamed { named_base = TInt; named_range = Some { lo = Some l; _ }; _ } -> Some (IntLit l)
  | TNamed n -> zero spec n.named_base
  | TSet _ | TMap _ -> None

let creation_default (spec : spec) fname ty =
  match pinned_literal spec fname with Some v -> Some v | None -> zero spec ty

(* What every valid initial state satisfies, each paired with the ID a
   violation is reported under: the initial predicate, then the invariants
   that apply in the initial state, in rule order. *)
let initial_conditions (spec : spec) : (string * expr) list =
  let invariants =
    List.filter_map
      (fun rule ->
        match rule.kind with
        | Ubiquitous { predicate; _ } -> Some (rule.id, predicate)
        | StateDriven { state; predicate; _ } when state = spec.initial.init_state ->
            Some (rule.id, predicate)
        | StateDriven _ | StateForbidEmit _ | Temporal _ | EventDriven _ -> None)
      spec.rules
  in
  (match spec.initial.init_where with Some predicate -> [ (initial_id, predicate) ] | None -> [])
  @ invariants

(* The declared states a rule with this guard can fire in, in declaration
   order: a superset of the states where the guard is satisfiable, read
   off its comparisons of [status] with a state (any other condition could
   hold in every state). Every state when the guard says nothing about it. *)
let guard_states_in ~states guard =
  let state_name = function
    | (Var s | StateLit s) when List.mem s states -> Some s
    | Var _ | StateLit _ | IntLit _ | BoolLit _ | StringLit _ | QualState _ | EnumLit _ | Quant _
    | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
        None
  in
  let all = states in
  let without excl = List.filter (fun s -> not (List.mem s excl)) all in
  let compare_with negated op other =
    match state_name other with
    | Some s -> if op = Eq <> negated then [ s ] else without [ s ]
    | None -> all
  in
  let rec holds_in negated = function
    | BinOp (((Eq | Neq) as op), Var v, other) when v = state_field -> compare_with negated op other
    | BinOp (((Eq | Neq) as op), other, Var v) when v = state_field -> compare_with negated op other
    | Not e -> holds_in (not negated) e
    | BinOp (Implies, l, r) -> holds_in negated (BinOp (Or, Not l, r))
    | BinOp (((And | Or) as op), l, r) ->
        (* De Morgan: under a negation, a conjunction is a disjunction *)
        let l = holds_in negated l and r = holds_in negated r in
        if op = And <> negated then List.filter (fun s -> List.mem s r) l
        else List.filter (fun s -> List.mem s l || List.mem s r) all
    | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
    | BinOp _ | In _ | Index _ | FieldAccess _ | Call _ ->
        all
  in
  match guard with None -> all | Some g -> holds_in false g

let guard_states (spec : spec) guard = guard_states_in ~states:spec.states guard

(* The names an expression reads (fields, params, bare state names), in
   first-occurrence order after [acc] *)
let expr_vars acc e =
  fold_expr
    (fun acc x ->
      match var_name x with Some v when not (List.mem v acc) -> acc @ [ v ] | Some _ | None -> acc)
    acc e
