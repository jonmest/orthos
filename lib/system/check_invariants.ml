open Ears
open Ast
module S = System_ast
module P = Product
open Check_ctx
open Check_lower
module T = Check_types

let scope_of (i : S.invariant) bound =
  {
    ids = [ i.inv_id ];
    line = i.inv_line;
    params = [];
    bound;
    addressed = [];
    created = None;
    in_body = true;
  }

let not_a_component ctx (i : S.invariant) v =
  if Option.is_some (component ctx v) then
    report ctx DuplicateDeclaration ~ids:[ i.inv_id ] ~line:i.inv_line
      "the member variable %s has the name of a component; rename it" v

(* --- Every m in P, Every m, n in P --- *)

(* A property of two members reads the second one, [n], and its ancestors
   as copies of the population and of its ancestors *)
let members ctx (i : S.invariant) ~var ~other ~pop =
  let ids = [ i.inv_id ] and line = i.inv_line in
  no_quantifier ctx ~ids ~line ~where:"an invariant" i.predicate;
  not_a_component ctx i var;
  let ctx, scope, shape =
    match other with
    | None -> (ctx, scope_of i [ (var, pop) ], T.One)
    | Some n ->
        not_a_component ctx i n;
        if n = var then
          report ctx DuplicateDeclaration ~ids ~line
            "Every %s, %s in %s names one member twice: name two distinct members" n n pop;
        ( { ctx with product = P.with_copies ctx.product (P.lineage ctx.product pop) },
          scope_of i [ (var, pop); (n, P.copy_name pop) ],
          T.Two )
  in
  let holds = expression ctx scope ~what:(i.inv_id ^ "'s predicate") ~expected:TBool i.predicate in
  { T.inv = i; pop; shape; holds }

(* --- Caps --- *)

let max_cap = 3

(* [count(...) <= c], [count(...) < c], [count(...) == 0], either way
   round: the count and the most members it allows *)
let cap_of (e : expr) =
  let count e =
    match S.aggregate_of e with
    | Some ({ agg_kind = Count; _ } as a) -> Some a
    | Some { agg_kind = Sum; _ } | None -> None
  in
  match e with
  | BinOp (op, l, r) -> (
      let at_most a c = Option.map (fun a -> (a, c)) (count a) in
      match (op, l, r) with
      | Lte, a, IntLit c | Gte, IntLit c, a -> at_most a c
      | Lt, a, IntLit c | Gt, IntLit c, a -> at_most a (c - 1)
      | Eq, a, IntLit 0 | Eq, IntLit 0, a -> at_most a 0
      | (Eq | Neq | Lt | Lte | Gt | Gte | And | Or | Implies | Add | Sub | Mul | Div | Mod), _, _ ->
          None)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

(* The member an aggregate is about, when it counts a parent's children:
   [on p] in [Every p in Q] for Q the counted population's parent *)
let aggregate_parent ctx (i : S.invariant) (a : S.aggregate) =
  let ids = [ i.inv_id ] and line = i.inv_line in
  let parent_pop =
    Option.map (fun (p, _) -> P.name p) (P.parent ctx.product (P.component ctx.product a.agg_pop))
  in
  match (i.head, a.agg_on) with
  | Whole, None -> Some None
  | Whole, Some k ->
      report ctx UnknownName ~ids ~line
        "on %s counts the children of one parent: name it in the head, Every p in %s shall have \
         count(%s in %s on p where ...) <= c"
        (show k)
        (Option.value parent_pop ~default:"Q")
        a.agg_var a.agg_pop;
      None
  | Members { other = Some _; _ }, (Some _ | None) ->
      report ctx TypeMismatch ~ids ~line
        "an aggregate is about the system or one member: Every m, n in P cannot count";
      None
  | Members { var; other = None; pop = _ }, None ->
      report ctx TypeMismatch ~ids ~line
        "the count of every member of %s does not depend on %s: write The system shall have \
         count(...) <= c, or count %s's children with on %s"
        a.agg_pop var var var;
      None
  | Members { var; pop; other = None }, Some k -> (
      match k with
      | Var v when v = var && parent_pop = Some pop -> Some (Some (var, pop))
      | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
      | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
          report ctx TypeMismatch ~ids ~line
            "count(%s in %s on %s ...) counts the children of the invariant's member: the parent \
             population of %s is %s, so write Every p in %s shall have count(%s in %s on p where \
             ...)"
            a.agg_var a.agg_pop (show k) a.agg_pop
            (Option.value parent_pop ~default:"none")
            (Option.value parent_pop ~default:"Q")
            a.agg_var a.agg_pop;
          None)

let cap ctx (i : S.invariant) ((a : S.aggregate), bound) =
  let ids = [ i.inv_id ] and line = i.inv_line in
  if not (is_population ctx a.agg_pop) then (
    report ctx UnknownName ~ids ~line "count(%s in %s ...): %s is not a population" a.agg_var
      a.agg_pop a.agg_pop;
    None)
  else if bound < 0 then (
    report ctx TypeMismatch ~ids ~line "%s never holds: a count is never negative"
      (show i.predicate);
    None)
  else
    match aggregate_parent ctx i a with
    | None -> None
    | Some parent ->
        not_a_component ctx i a.agg_var;
        let bound_vars = (a.agg_var, a.agg_pop) :: Option.to_list parent in
        let holds =
          expression ctx (scope_of i bound_vars) ~what:(i.inv_id ^ "'s condition") ~expected:TBool
            a.agg_body
        in
        Some
          {
            T.inv = i;
            pop = a.agg_pop;
            shape = T.Cap { bound; per_parent = Option.is_some parent };
            holds;
          }

(* --- Aggregates through accumulators --- *)

(* The component a product name is of: [c] in [c.f], [c#present], [c.p] *)
let component_of name =
  let cut =
    match (String.index_opt name '.', String.index_opt name '#') with
    | Some i, Some j -> Some (min i j)
    | Some i, None | None, Some i -> Some i
    | None, None -> None
  in
  Option.map (fun i -> String.sub name 0 i) cut

let names (e : expr) =
  List.rev
    (fold_expr
       (fun acc x ->
         match (var_name x, call_of x) with
         | Some v, _ -> v :: acc
         | None, Some (f, _) -> f :: acc
         | None, None -> acc)
       [] e)

(* The fields of the counted member a term reads, after its predicates are
   expanded *)
let fields_read ctx pop e =
  List.sort_uniq compare
    (List.filter_map
       (fun n ->
         match component_of n with
         | Some c when c = pop ->
             Some (String.sub n (String.length c + 1) (String.length n - String.length c - 1))
         | Some _ | None -> None)
       (names (Elaborate.expr ctx.product.base e)))

(* S7: a term an aggregate reads is the counted member's own, so that a
   step changes the aggregate by the change of the one member it steps *)
let reads_only_the_member ctx (i : S.invariant) (a : S.aggregate) lowered =
  match
    List.find_opt
      (fun n -> match component_of n with Some c -> c <> a.agg_pop | None -> false)
      (names (Elaborate.expr ctx.product.base lowered))
  with
  | Some n ->
      shape ctx ~ids:[ i.inv_id ] ~line:i.inv_line S7
        "%s reads %s: a term an aggregate counts or sums reads only the counted member, since a \
         change to anything else would change every member's term at once"
        (show (S.aggregate a))
        n
  | None -> ()

(* The fields a member's rules for an event change *)
let changed_by (c : P.component) event =
  List.concat_map
    (fun (r : Ast.rule) ->
      match r.kind with
      | EventDriven { event = e; outcome = Transition { target; updates; _ }; _ } when e = event ->
          (match target with Goto _ -> [ state_field ] | Stay -> []) @ List.map fst updates
      | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> [])
    c.spec.rules

(* S7: no [step every] changes what an aggregate reads, since every member
   would change at once *)
let untouched_by_broadcasts ctx (i : S.invariant) (a : S.aggregate) lowered =
  let read = fields_read ctx a.agg_pop lowered in
  let c = P.component ctx.product a.agg_pop in
  List.iter
    (fun (r : S.rule) ->
      List.iter
        (fun (act : S.action) ->
          match act with
          | Step_every { pop; call; _ } when pop = a.agg_pop -> (
              match List.filter (fun f -> List.mem f read) (changed_by c call.call_event) with
              | f :: _ ->
                  shape ctx ~ids:[ i.inv_id ] ~line:i.inv_line S7
                    "%s steps every member of %s with %s, which changes %s, read by %s: the proof \
                     follows an aggregate one member at a time, and a step of every member at once \
                     is outside it"
                    r.id pop call.call_event f
                    (show (S.aggregate a))
              | [] -> ())
          | Step_every _ | Create _ | Step _ -> ())
        (S.effects_of r))
    ctx.product.system.rules

let accumulator ctx (i : S.invariant) index (a : S.aggregate) =
  let ids = [ i.inv_id ] and line = i.inv_line in
  if not (is_population ctx a.agg_pop) then (
    report ctx UnknownName ~ids ~line "%s: %s is not a population" (show (S.aggregate a)) a.agg_pop;
    None)
  else
    match aggregate_parent ctx i a with
    | None -> None
    | Some parent ->
        not_a_component ctx i a.agg_var;
        let scope = scope_of i [ (a.agg_var, a.agg_pop) ] in
        let what =
          i.inv_id ^ "'s " ^ match a.agg_kind with Count -> "condition" | Sum -> "term"
        in
        let expected = match a.agg_kind with Count -> TBool | Sum -> TInt in
        let errors = List.length !(ctx.found) in
        let lowered = expression ctx scope ~what ~expected a.agg_body in
        if List.length !(ctx.found) > errors then None
        else (
          reads_only_the_member ctx i a lowered;
          untouched_by_broadcasts ctx i a lowered;
          let condition, value =
            match a.agg_kind with Count -> (lowered, IntLit 1) | Sum -> (BoolLit true, lowered)
          in
          Some
            ( S.aggregate a,
              {
                T.acc =
                  Printf.sprintf "#%s %s.%d"
                    (match a.agg_kind with Count -> "count" | Sum -> "sum")
                    i.inv_id index;
                counted = a.agg_pop;
                per_parent = Option.is_some parent;
                condition;
                value;
              } ))

(* An invariant comparing aggregates with anything: each aggregate read
   through its accumulator, an Int *)
let aggregated ctx (i : S.invariant) aggregates =
  let ids = [ i.inv_id ] and line = i.inv_line in
  no_quantifier ctx ~ids ~line ~where:"an invariant" i.predicate;
  let accs =
    List.filter_map Fun.id (List.mapi (fun n a -> accumulator ctx i (n + 1) a) aggregates)
  in
  if List.length accs <> List.length aggregates then None
  else
    let rec replace (e : expr) =
      match List.assoc_opt e accs with
      | Some acc -> Var acc.acc
      | None -> (
          match e with
          | BinOp (op, l, r) -> BinOp (op, replace l, replace r)
          | Not a -> Not (replace a)
          | In (l, r) -> In (replace l, replace r)
          | Index (l, r) -> Index (replace l, replace r)
          | FieldAccess (a, f) -> FieldAccess (replace a, f)
          | Call (f, args) -> Call (f, List.map replace args)
          | Quant (q, v, p, body) -> Quant (q, v, p, replace body)
          | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ -> e)
    in
    let params =
      List.map
        (fun (_, (acc : T.accumulator)) -> { S.param_name = acc.acc; param_ty = TInt; per = None })
        accs
    in
    let bound, pop =
      match i.head with
      | Members { var; pop; _ } -> ([ (var, pop) ], pop)
      | Whole -> ([], (snd (List.hd accs)).counted)
    in
    let holds =
      expression ctx
        { (scope_of i bound) with params }
        ~what:(i.inv_id ^ "'s predicate") ~expected:TBool (replace i.predicate)
    in
    Some { T.inv = i; pop; shape = T.Aggregate (List.map snd accs); holds }

let check ctx (i : S.invariant) =
  let ids = [ i.inv_id ] and line = i.inv_line in
  match (cap_of i.predicate, S.aggregates i.predicate, i.head) with
  | Some ((_, bound) as c), _, (Whole | Members _) when bound <= max_cap -> cap ctx i c
  | _, (_ :: _ as aggregates), (Whole | Members _) -> aggregated ctx i aggregates
  | None, [], Members { pop; _ } when not (is_population ctx pop) ->
      report ctx UnknownName ~ids ~line
        "%s is not a population: Every m in P quantifies over the members of one" pop;
      None
  | None, [], Members { var; other; pop } -> Some (members ctx i ~var ~other ~pop)
  | (Some _ | None), [], Whole ->
      shape ctx ~ids ~line V1
        "a property of the system as a whole counts or sums members: The system shall have count(m \
         in P where ...) <= c, or sum(m in P, ...) compared with what it is bounded by (a property \
         of every member is Every m in P shall have ...)";
      None
  | Some _, [], Members _ -> None
