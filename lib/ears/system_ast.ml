(* A system file ([.system]): the specs a system is made of, how many
   instances each has and how they are related, and the rules and
   invariants that span them (System files in docs/site/src/reference/spec-language.md).

   Member specs stay ordinary specs. The system file adds:
   - components: [one host: HostRelease] (exactly one instance) and
     [many remotes: Remote by String on points via point] (instances keyed
     by a String; each remote is a child of the point its [point] field
     names, fixed when it is created);
   - system events, whose params may hold one value per instance of a
     population: [per points (c_min: Int)];
   - system rules, in the EARS shape, whose effects create an instance,
     step one instance or step every instance of a population;
   - system invariants over one member of a population, or over every two
     distinct members of it, in their context (the singletons and their
     ancestors).

   Expressions are spec expressions ({!Ast.expr}), with three forms that
   only system files write:
   - [x.f], a field of a component instance: [FieldAccess (x, f)], where
     [x] is a singleton's name, a member bound by a quantifier or a
     [step every], or [P[k]];
   - [x.p(args)], a named predicate of the instance's spec:
     [Call (method_name p, x :: args)];
   - [all m in P (body)] and [any m in P (body)]: [Quant (q, m, P, body)]. *)

(* How many instances a component has *)
type kind =
  | One  (** exactly one, in a valid initial state of its spec from the start *)
  | Many of { key : Ast.ty; parent : parent option }
      (** any number, created by system rules and keyed by [key] *)

(* [on points via point]: each member is a child of the instance of
   [parent_pop] whose key its field [via] holds *)
and parent = { parent_pop : string; via : string }

type component = {
  name : string;  (** how rules name it: [host], [remotes] *)
  spec_alias : string;  (** the import alias of its spec *)
  kind : kind;
  comp_line : int;
}

(* A system event's param; [per = Some P] holds one value per instance of
   population [P] *)
type param = { param_name : string; param_ty : Ast.ty; per : string option }
type event = { ev_name : string; ev_params : param list; ev_line : int }

(* A member event a system rule steps a target with, and its arguments *)
type step_call = { call_event : string; args : Ast.expr list }

(* The instance a [step] addresses *)
type target =
  | Singleton of string  (** [step host with ...] *)
  | Instance of string * Ast.expr  (** [step points[at] with ...] *)

type action =
  | Create of {
      pop : string;
      key : Ast.expr;
      on : Ast.expr option;  (** the parent's key, for a population with a parent *)
      values : (string * Ast.expr) list;  (** [with f = e, ...] *)
      then_step : step_call option;  (** [and step it with E(...)] *)
    }
      (** [create P[k] [on k'] [with ...] [and step it with ...]]: a new member, in a valid initial
          state of its spec with these values, then stepped with the event *)
  | Step of { target : target; call : step_call }
  | Step_every of { var : string; pop : string; on : Ast.expr option; call : step_call }
      (** [step every m in P [on k] with E(...)]: every member of [P] (the children of the parent
          with key [k]), the arguments reading [m] *)

type outcome = Effects of action list | Reject of string | Ignore of string

type rule = {
  id : string;
  event : string;
  params : string list;  (** as written in [When E(...) occurs] *)
  guard : Ast.expr option;
  outcome : outcome;
  line : int;
}

(* What an invariant is about: [Every m in P], [Every m, n in P] for
   every two distinct members, or [The system] as a whole *)
type head = Members of { var : string; other : string option; pop : string } | Whole
type invariant = { inv_id : string; head : head; predicate : Ast.expr; inv_line : int }
type aggregate_kind = Count | Sum

type aggregate = {
  agg_kind : aggregate_kind;
  agg_var : string;
  agg_pop : string;
  agg_on : Ast.expr option;
  agg_body : Ast.expr;
}

type t = {
  name : string;
  imports : Ast.import_decl list;  (** member specs and definitions files *)
  components : component list;  (** in declaration order *)
  events : event list;
  rules : rule list;
  invariants : invariant list;
}

(* The name a method call [x.p(...)] is encoded under. No predicate name
   starts with a dot. *)
let method_name p = "." ^ p

let method_of fn =
  if String.length fn > 1 && fn.[0] = '.' then Some (String.sub fn 1 (String.length fn - 1))
  else None

(* An aggregate is encoded as a call no predicate can be named: [#count]
   or [#sum] of the variable, the population, the body and the parent *)
let aggregate_name = function Count -> "#count" | Sum -> "#sum"

let aggregate a =
  Ast.Call
    ( aggregate_name a.agg_kind,
      Ast.Var a.agg_var :: Ast.Var a.agg_pop :: a.agg_body :: Option.to_list a.agg_on )

let aggregate_of (e : Ast.expr) =
  let make agg_kind v p body on =
    Some { agg_kind; agg_var = v; agg_pop = p; agg_on = on; agg_body = body }
  in
  match e with
  | Call (fn, Var v :: Var p :: body :: rest) -> (
      let kind =
        if fn = aggregate_name Count then Some Count
        else if fn = aggregate_name Sum then Some Sum
        else None
      in
      match (kind, rest) with
      | Some k, [] -> make k v p body None
      | Some k, [ on ] -> make k v p body (Some on)
      | Some _, _ :: _ :: _ | None, _ -> None)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ | Quant _ ->
      None

let rec aggregates (e : Ast.expr) =
  match aggregate_of e with Some a -> [ a ] | None -> List.concat_map aggregates (Ast.children e)

let per_params (e : event) =
  List.filter_map (fun p -> Option.map (fun pop -> (p.param_name, pop)) p.per) e.ev_params

let has_per_params (sys : t) = List.exists (fun e -> per_params e <> []) sys.events

let rec uses_as_key name (e : Ast.expr) =
  match e with
  | Index (_, Var v) | In (Var v, _) -> v = name
  | Index (m, k) | In (m, k) | BinOp (_, m, k) -> uses_as_key name m || uses_as_key name k
  | Not e | FieldAccess (e, _) -> uses_as_key name e
  | Quant (_, v, _, body) -> if v = name then false else uses_as_key name body
  | Call (_, args) -> List.exists (uses_as_key name) args
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ -> false

let find_component (sys : t) name =
  List.find_opt (fun (c : component) -> c.name = name) sys.components

let find_event (sys : t) name = List.find_opt (fun (e : event) -> e.ev_name = name) sys.events
let is_population (c : component) = match c.kind with Many _ -> true | One -> false
let parent_of (c : component) = match c.kind with Many { parent; _ } -> parent | One -> None

(* The targets a rule's effects step or create, in order *)
let effects_of (r : rule) : action list =
  match r.outcome with Effects es -> es | Reject _ | Ignore _ -> []

let changes_state (r : rule) =
  match r.outcome with Effects _ -> true | Reject _ | Ignore _ -> false

(* Source syntax of a system expression, for messages: the forms only
   system files write are rendered as written, the rest as in specs *)
let rec string_of_expr (e : Ast.expr) =
  let display =
    Ast.map_expr (fun (e : Ast.expr) : Ast.expr ->
        match e with
        | FieldAccess (b, f) -> Var (Ast.string_of_expr b ^ "." ^ f)
        | Call (fn, base :: args) when Option.is_some (method_of fn) ->
            Call (Ast.string_of_expr base ^ "." ^ Option.get (method_of fn), args)
        | Call _ when Option.is_some (aggregate_of e) ->
            Var (string_of_aggregate (Option.get (aggregate_of e)))
        | Quant (q, v, p, body) ->
            Var
              (Printf.sprintf "%s %s in %s (%s)"
                 (match q with All -> "all" | Any -> "any")
                 v p (Ast.string_of_expr body))
        | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
        | BinOp _ | Not _ | In _ | Index _ | Call _ ->
            e)
  in
  Ast.string_of_expr (display e)

and string_of_aggregate a =
  let on = match a.agg_on with Some k -> " on " ^ string_of_expr k | None -> "" in
  match a.agg_kind with
  | Count ->
      Printf.sprintf "count(%s in %s%s where %s)" a.agg_var a.agg_pop on (string_of_expr a.agg_body)
  | Sum -> Printf.sprintf "sum(%s in %s%s, %s)" a.agg_var a.agg_pop on (string_of_expr a.agg_body)
