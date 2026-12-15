open Ears
open Ast
module S = System_ast
module P = Product
open Check_ctx

let unknown ctx scope fmt = report ctx UnknownName ~ids:scope.ids ~line:scope.line fmt

let instance_not_value ctx scope what =
  report ctx TypeMismatch ~ids:scope.ids ~line:scope.line
    "%s is an instance, not a value: read one of its fields, as %s.field" what what

let rec lower ctx scope e =
  match e with
  | IntLit _ | BoolLit _ | StringLit _ | EnumLit _ -> e
  | StateLit s ->
      unknown ctx scope "unknown name %s: qualify a state with its spec's alias (Alias::%s)" s s;
      e
  | Var v -> lower_var ctx scope e v
  | QualState (alias, s) -> lower_qualified_state ctx scope e alias s
  | FieldAccess (base, f) -> lower_field_access ctx scope e base f
  | Call _ when Option.is_some (S.aggregate_of e) ->
      shape ctx ~ids:scope.ids ~line:scope.line S7
        "%s is an aggregate, which only an invariant reads, and not inside another aggregate: a \
         rule that needs a count keeps a counter on the parent, and an invariant proves it right \
         (Every p in Q shall have p.n == count(m in P on p where ...))"
        (show e);
      e
  | Call (fn, base :: args) when Option.is_some (S.method_of fn) ->
      lower_method_call ctx scope e (Option.get (S.method_of fn)) base args
  | Call (fn, args) -> lower_call ctx scope fn args
  | Index (Var x, k) when Option.is_some (find_param scope x) -> lower_param_index ctx scope x k
  | Index (Var pop, _) when is_population ctx pop ->
      instance_not_value ctx scope (show e);
      e
  | Index (m, k) -> Index (lower ctx scope m, lower ctx scope k)
  | In (k, Var pop) when is_population ctx pop ->
      if not (addressed_key scope ~pop k) then
        not_addressed ctx scope (Printf.sprintf "%s in %s" (show k) pop);
      Var (P.present pop)
  | In (a, b) -> In (lower ctx scope a, lower ctx scope b)
  | Quant (q, v, pop, body) -> lower_quantifier ctx scope e q v pop body
  | BinOp (op, l, r) -> BinOp (op, lower ctx scope l, lower ctx scope r)
  | Not a -> Not (lower ctx scope a)

and lower_var ctx scope e v =
  match find_param scope v with
  | Some { per = None; _ } -> e
  | Some { per = Some pop; _ } ->
      report ctx TypeMismatch ~ids:scope.ids ~line:scope.line
        "%s holds one value per member of %s: index it by one, as %s[m] or %s[m.parent_field]" v pop
        v v;
      e
  | None ->
      if Option.is_some (component ctx v) || List.mem_assoc v scope.bound then
        instance_not_value ctx scope v
      else
        unknown ctx scope "unknown name %s%s" v
          (Typecheck.suggest v
             (List.map (fun (p : S.param) -> p.param_name) scope.params
             @ List.map (fun (c : P.component) -> P.name c) ctx.product.components));
      e

and lower_qualified_state ctx scope e alias s =
  match member_alias ctx alias with
  | Some c ->
      if not (List.mem s c.spec.states) then
        unknown ctx scope "unknown state %s::%s%s" alias s (Typecheck.suggest s c.spec.states);
      EnumLit (P.state_enum c, s)
  | None ->
      if definitions_alias ctx alias then Var (qualify alias s)
      else (
        unknown ctx scope "unknown alias %s in %s::%s" alias alias s;
        e)

and lower_field_access ctx scope e base f =
  match entity ctx scope base with
  | Some cname ->
      let c = P.component ctx.product cname in
      if not (List.mem_assoc f c.spec.fields) then
        unknown ctx scope "%s has no field %s%s" (show base) f
          (Typecheck.suggest f (List.map fst c.spec.fields));
      Var (P.field cname f)
  | None -> e

(* [base.p(args)]: a member's predicate *)
and lower_method_call ctx scope e p base args =
  let args = List.map (lower ctx scope) args in
  match entity ctx scope base with
  | Some cname ->
      let c = P.component ctx.product cname in
      if
        not
          (List.exists
             (fun (d : predicate) -> d.pred_name = p && not (is_linked p))
             c.spec.predicates)
      then
        unknown ctx scope "%s has no predicate %s%s" (show base) p
          (Typecheck.suggest p (List.map (fun (d : predicate) -> d.pred_name) c.spec.predicates));
      Call (P.predicate cname p, args)
  | None -> e

and lower_call ctx scope fn args =
  if not (List.exists (fun (d : predicate) -> d.pred_name = fn) ctx.product.base.predicates) then
    unknown ctx scope
      "unknown predicate %s: call a member's predicate as m.%s(...), or one of a definitions file \
       as alias::%s(...)"
      fn fn fn;
  Call (fn, List.map (lower ctx scope) args)

(* [x[k]] for a param [x] *)
and lower_param_index ctx scope x k =
  match find_param scope x with
  | Some { per = Some pop; _ } ->
      let tracked =
        (match k with
          | Var m -> List.assoc_opt m scope.bound = Some pop
          | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
          | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
              false)
        || Option.is_some (parent_of_member ctx scope ~pop k)
        || addressed_key scope ~pop k
      in
      if not tracked then not_addressed ctx scope (Printf.sprintf "%s for %s[%s]" x pop (show k));
      Var x
  | Some { per = None; _ } | None ->
      report ctx TypeMismatch ~ids:scope.ids ~line:scope.line
        "%s holds one value: it cannot be indexed" x;
      Var x

and lower_quantifier ctx scope e q v pop body =
  if scope.in_body then
    shape ctx ~ids:scope.ids ~line:scope.line S3
      "a quantifier inside another (%s) relates two members: v1 proves properties of one member at \
       a time"
      (show e);
  if not (is_population ctx pop) then (
    report ctx UnknownName ~ids:scope.ids ~line:scope.line "%s %s in %s: %s is not a population"
      (match q with All -> "all" | Any -> "any")
      v pop pop;
    e)
  else (
    if
      Option.is_some (find_param scope v)
      || Option.is_some (component ctx v)
      || List.mem_assoc v scope.bound
    then
      report ctx DuplicateDeclaration ~ids:scope.ids ~line:scope.line
        "the member variable %s shadows a param, a component or another member variable; rename it"
        v;
    let body = lower ctx { scope with bound = (v, pop) :: scope.bound; in_body = true } body in
    match q with
    | All -> BinOp (Or, Not (Var (P.present pop)), body)
    | Any -> BinOp (And, Var (P.present pop), body))

(* --- Types --- *)

let typed ctx scope ~what ~expected e =
  let params = List.map (fun (p : S.param) -> (p.param_name, p.param_ty)) scope.params in
  ctx.found :=
    List.rev_append
      (Typecheck.check_expr ctx.product.base ~params ~ids:scope.ids ~line:scope.line ~what ~expected
         e)
      !(ctx.found)

(* --- State-scoped fields across components --- *)

(* Facts a condition gives about components' states: each component's
   possible states, when it says anything about them *)
type facts = (string * string list) list

let states_of ctx cname = (P.component ctx.product cname).spec.states

(* [Some (c, equal, s)] for [c.status == s] ([equal]) or [c.status != s] *)
let compare_status ctx = function
  | BinOp (((Eq | Neq) as op), Var f, EnumLit (_, s))
  | BinOp (((Eq | Neq) as op), EnumLit (_, s), Var f) -> (
      match String.index_opt f '.' with
      | Some i when String.sub f (i + 1) (String.length f - i - 1) = state_field ->
          let cname = String.sub f 0 i in
          if Option.is_some (component ctx cname) then Some (cname, op = Eq, s) else None
      | Some _ | None -> None)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte | And | Or | Implies | Add | Sub | Mul | Div | Mod), _, _)
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

let meet (a : facts) (b : facts) : facts =
  List.fold_left
    (fun acc (c, ss) ->
      match List.assoc_opt c acc with
      | Some ss' -> (c, List.filter (fun s -> List.mem s ss') ss) :: List.remove_assoc c acc
      | None -> (c, ss) :: acc)
    a b

let join (a : facts) (b : facts) : facts =
  List.filter_map
    (fun (c, ss) ->
      Option.map
        (fun ss' -> (c, ss @ List.filter (fun s -> not (List.mem s ss)) ss'))
        (List.assoc_opt c b))
    a

let rec when_true ctx e : facts =
  match compare_status ctx e with
  | Some (c, true, s) -> [ (c, [ s ]) ]
  | Some (c, false, s) -> [ (c, List.filter (( <> ) s) (states_of ctx c)) ]
  | None -> (
      match e with
      | BinOp (And, l, r) -> meet (when_true ctx l) (when_true ctx r)
      | BinOp (Or, l, r) -> join (when_true ctx l) (when_true ctx r)
      | Not a -> when_false ctx a
      | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
      | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte | Implies | Add | Sub | Mul | Div | Mod), _, _)
      | In _ | Index _ | FieldAccess _ | Call _ ->
          [])

and when_false ctx e : facts =
  match compare_status ctx e with
  | Some (c, true, s) -> [ (c, List.filter (( <> ) s) (states_of ctx c)) ]
  | Some (c, false, s) -> [ (c, [ s ]) ]
  | None -> (
      match e with
      | BinOp (Or, l, r) -> meet (when_false ctx l) (when_false ctx r)
      | BinOp (And, l, r) -> join (when_false ctx l) (when_false ctx r)
      | Not a -> when_true ctx a
      | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
      | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte | Implies | Add | Sub | Mul | Div | Mod), _, _)
      | In _ | Index _ | FieldAccess _ | Call _ ->
          [])

(* A field that exists only in some states of its component is read only
   where the expression pins the component to them *)
let rec check_pinned ctx scope (facts : facts) e =
  let go = check_pinned ctx scope facts in
  match e with
  | Var f -> (
      match P.field_scope_of ctx.product f with
      | Some (c, states) ->
          let possible = Option.value (List.assoc_opt (P.name c) facts) ~default:c.spec.states in
          if not (List.for_all (fun s -> List.mem s states) possible) then
            report ctx FieldOutOfState ~ids:scope.ids ~line:scope.line
              "%s exists only in %s, but this expression does not pin %s.status to %s" f
              (String.concat ", " states) (P.name c)
              (match states with [ s ] -> s | _ -> "one of them")
      | None -> ())
  | BinOp (And, l, r) ->
      check_pinned ctx scope (meet facts (when_true ctx r)) l;
      check_pinned ctx scope (meet facts (when_true ctx l)) r
  | BinOp (Or, l, r) ->
      check_pinned ctx scope (meet facts (when_false ctx r)) l;
      check_pinned ctx scope (meet facts (when_false ctx l)) r
  | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte | Implies | Add | Sub | Mul | Div | Mod), l, r)
  | In (l, r)
  | Index (l, r) ->
      go l;
      go r
  | Not a | FieldAccess (a, _) | Quant (_, _, _, a) -> go a
  | Call (_, args) -> List.iter go args
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ -> ()

let pinned ctx scope ?(facts = []) e =
  check_pinned ctx scope facts (Elaborate.expr ctx.product.base e)

(* One expression: lowered, typed and checked for state-scoped reads *)
let expression ctx scope ?facts ~what ~expected e =
  let errors = List.length !(ctx.found) in
  let lowered = lower ctx scope e in
  (* Types and state scoping are checked on what lowered cleanly *)
  if List.length !(ctx.found) = errors then (
    typed ctx scope ~what ~expected lowered;
    if List.length !(ctx.found) = errors then pinned ctx scope ?facts lowered);
  lowered

(* --- Quantifier placement (S3) --- *)

let quantifiers e =
  List.rev
    (fold_expr
       (fun acc x ->
         match x with
         | Quant (q, v, p, _) -> (q, v, p) :: acc
         | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
         | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
             acc)
       [] e)

let no_quantifier ctx ~ids ~line ~where e =
  match quantifiers e with
  | [] -> ()
  | (q, v, p) :: _ ->
      shape ctx ~ids ~line S3 "%s quantifies (%s %s in %s): %s" where
        (match q with All -> "all" | Any -> "any")
        v p
        (match where with
        | "an invariant" ->
            "an invariant already holds for every member; to relate two members, name both: Every \
             m, n in P shall have ..."
        | _ ->
            "a value computed from several members (a count, a minimum, a choice) is an aggregate, \
             outside the generic proof")
