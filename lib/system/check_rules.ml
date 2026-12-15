open Ears
open Ast
module S = System_ast
module P = Product
open Check_types
open Check_ctx
open Check_lower

let target_name = function
  | S.Create { pop; _ } -> pop
  | S.Step { target = Singleton c | Instance (c, _); _ } -> c
  | S.Step_every { pop; _ } -> pop

let describe = function
  | S.Create { pop; key; _ } -> Printf.sprintf "create %s[%s]" pop (show key)
  | S.Step { target = Singleton c; _ } -> "step " ^ c
  | S.Step { target = Instance (c, k); _ } -> Printf.sprintf "step %s[%s]" c (show k)
  | S.Step_every { var; pop; on = None; _ } -> Printf.sprintf "step every %s in %s" var pop
  | S.Step_every { var; pop; on = Some k; _ } ->
      Printf.sprintf "step every %s in %s on %s" var pop (show k)

(* The instances a rule's actions address, by population: those it
   creates or steps, the parent a member is created on, and the parent
   whose children it steps *)
let addressing_of ctx (actions : S.action list) =
  List.concat_map
    (fun (a : S.action) ->
      match a with
      | Create { pop; key; on; _ } ->
          (pop, key)
          ::
          (match (Option.bind (component ctx pop) (fun c -> S.parent_of c.decl), on) with
          | Some p, Some k -> [ (p.parent_pop, k) ]
          | Some _, None | None, _ -> [])
      | Step { target = Instance (pop, key); _ } -> [ (pop, key) ]
      | Step { target = Singleton _; _ } -> []
      | Step_every { pop; on = Some k; _ } -> (
          match Option.bind (component ctx pop) (fun c -> S.parent_of c.decl) with
          | Some p -> [ (p.parent_pop, k) ]
          | None -> [])
      | Step_every { on = None; _ } -> [])
    actions

let rec is_ancestor ctx ~of_:child pop =
  match Option.bind (component ctx child) (fun c -> S.parent_of c.decl) with
  | Some p -> p.parent_pop = pop || is_ancestor ctx ~of_:p.parent_pop pop
  | None -> false

(* S6: one step per component *)
let rec check_distinct_targets ctx ~ids ~line = function
  | [] -> ()
  | a :: rest ->
      (match List.find_opt (fun b -> target_name b = target_name a) rest with
      | Some b ->
          shape ctx ~ids ~line S6
            "%s and %s both step %s: a system step applies each target's own step once, to its \
             pre-state, all or nothing, so one component cannot take two steps in it"
            (describe a) (describe b) (target_name a)
      | None -> ());
      check_distinct_targets ctx ~ids ~line rest

(* One key per population *)
let rec check_one_key_per_population ctx ~ids ~line = function
  | [] -> ()
  | (pop, k) :: rest ->
      (match List.find_opt (fun (p, k') -> p = pop && k' <> k) rest with
      | Some (_, k') ->
          shape ctx ~ids ~line S5
            "the rule addresses two instances of %s (%s[%s] and %s[%s]): a rule changes one \
             instance and its own children, so that a step of any other instance leaves the \
             tracked ones alone"
            pop pop (show k) pop (show k')
      | None -> ());
      check_one_key_per_population ctx ~ids ~line rest

(* Two instances addressed by key: a member and its ancestor (a parent's
   counter kept with its children, which the proof follows through the
   member's anonymous siblings), or two unrelated instances (S5) *)
let check_keyed_pair ctx ~ids ~line keyed =
  match keyed with
  | a :: b :: _ ->
      let pa = target_name a and pb = target_name b in
      if not (is_ancestor ctx ~of_:pa pb || is_ancestor ctx ~of_:pb pa) then
        shape ctx ~ids ~line S5
          "%s and %s address two unrelated instances: a rule changes one instance and its own \
           children"
          (describe a) (describe b)
  | [ _ ] | [] -> ()

let describe_addressing addressing =
  String.concat ", " (List.map (fun (p, k) -> Printf.sprintf "%s[%s]" p (show k)) addressing)

(* A singleton step next to addressed instances that are not a member the
   rule is about: whether it changes would depend on members the proof
   does not track. A member and a singleton together are a shared counter,
   which the proof follows through the member's anonymous siblings. *)
let check_singleton_step ctx ~ids ~line ~member ~addressing c =
  match member with
  | Some _ -> ()
  | None ->
      if addressing <> [] then
        shape ctx ~ids ~line S5
          "the rule addresses %s and also steps %s: whether %s changes would depend on members the \
           proof does not track; step only the addressed instance and its children"
          (describe_addressing addressing) c c

let check_step_every ctx ~ids ~line ~keyed ~addressing (a : S.action) pop on =
  let parent = Option.bind (component ctx pop) (fun c -> S.parent_of c.decl) in
  match (on, parent) with
  | Some _, None ->
      report ctx TypeMismatch ~ids ~line "%s: %s has no parent, so `on` has nothing to name"
        (describe a) pop
  | None, _ when addressing <> [] ->
      shape ctx ~ids ~line S5
        "the rule addresses %s but %s steps every member of %s: only the addressed instance's own \
         children (`on` its key) may be stepped, or members elsewhere change with it"
        (describe_addressing addressing) (describe a) pop
  | Some _, Some p -> (
      match List.find_opt (fun b -> target_name b <> p.parent_pop) keyed with
      | Some m ->
          shape ctx ~ids ~line S5
            "%s steps members next to %s, which is not their parent: a rule changes one instance \
             and its own children"
            (describe a) (describe m)
      | None -> ())
  | None, _ -> ()

(* S5 and S6 on one rule's actions *)
let check_scope ctx (r : S.rule) actions addressing =
  let ids = [ r.id ] and line = r.line in
  check_distinct_targets ctx ~ids ~line actions;
  check_one_key_per_population ctx ~ids ~line addressing;
  let keyed =
    List.filter
      (fun (a : S.action) ->
        match a with
        | Create _ | Step { target = Instance _; _ } -> true
        | Step { target = Singleton _; _ } | Step_every _ -> false)
      actions
  in
  check_keyed_pair ctx ~ids ~line keyed;
  List.iter
    (fun (a : S.action) ->
      let member = List.find_opt (fun b -> b != a) keyed in
      match a with
      | Step { target = Singleton c; _ } ->
          check_singleton_step ctx ~ids ~line ~member ~addressing c
      | Create _ | Step { target = Instance _; _ } -> ()
      | Step_every { pop; on; _ } -> check_step_every ctx ~ids ~line ~keyed ~addressing a pop on)
    actions

(* A member event a target is stepped with, and its arguments *)
let check_call ctx scope ~facts (c : P.component) (call : S.step_call) =
  match find_signature call.call_event c.spec.events with
  | None ->
      report ctx UnknownName ~ids:scope.ids ~line:scope.line "%s has no event %s%s"
        c.decl.spec_alias call.call_event
        (Typecheck.suggest call.call_event
           (List.map (fun (s : signature) -> s.sig_name) c.spec.events));
      []
  | Some s ->
      let n = List.length s.sig_params and m = List.length call.args in
      if n <> m then (
        report ctx SignatureMismatch ~ids:scope.ids ~line:scope.line
          "%s takes %d argument%s (%s), got %d" call.call_event n
          (if n = 1 then "" else "s")
          (String.concat ", " (List.map fst s.sig_params))
          m;
        [])
      else
        List.map2
          (fun (p, ty) arg ->
            no_quantifier ctx ~ids:scope.ids ~line:scope.line ~where:"an argument" arg;
            expression ctx scope ~facts
              ~what:(Printf.sprintf "%s's argument %s" call.call_event p)
              ~expected:(P.ty_of c ty) arg)
          s.sig_params call.args

let population ctx scope pop =
  let ids = scope.ids and line = scope.line in
  match component ctx pop with
  | Some c when P.is_population c -> Some c
  | Some _ ->
      report ctx TypeMismatch ~ids ~line "%s is a singleton: step it as `step %s with ...`" pop pop;
      None
  | None ->
      report ctx UnknownName ~ids ~line "unknown component %s" pop;
      None

let check_key ctx scope ~facts (c : P.component) k =
  ignore
    (expression ctx scope ~facts
       ~what:(P.name c ^ "'s key")
       ~expected:(Option.value (P.key_ty c) ~default:TString)
       k)

(* The values a [create] sets, each checked against the new member's fields *)
let created_values ctx scope ~facts (c : P.component) values =
  let ids = scope.ids and line = scope.line in
  let initial = c.spec.initial.init_state in
  let seen = Hashtbl.create 8 in
  List.filter_map
    (fun (f, v) ->
      if Hashtbl.mem seen f then report ctx DuplicateDeclaration ~ids ~line "%s is set twice" f;
      Hashtbl.replace seen f ();
      no_quantifier ctx ~ids ~line ~where:"a created value" v;
      match List.assoc_opt f c.spec.fields with
      | None ->
          report ctx UnknownName ~ids ~line "%s has no field %s%s" c.decl.spec_alias f
            (Typecheck.suggest f (List.map fst c.spec.fields));
          None
      | Some _ when f = state_field ->
          report ctx InvalidUpdate ~ids ~line
            "a new member starts in its initial state %s; step it to move it (`and step it with \
             ...`)"
            initial;
          None
      | Some ty when starts_empty ty ->
          report ctx InvalidUpdate ~ids ~line "%s is a %s, which starts empty" f (string_of_ty ty);
          None
      | Some _ when not (field_exists_in c.spec ~state:initial f) ->
          report ctx FieldOutOfState ~ids ~line "%s exists only in %s, not in the initial state %s"
            f
            (String.concat ", " (field_states c.spec f))
            initial;
          None
      | Some ty ->
          Some
            ( f,
              expression ctx scope ~facts
                ~what:(Printf.sprintf "the value of %s" f)
                ~expected:(P.ty_of c ty) v ))
    values

let check_create ctx scope ~facts ~pop ~key ~on ~values ~then_step =
  let ids = scope.ids and line = scope.line in
  match population ctx scope pop with
  | None -> None
  | Some c ->
      check_key ctx scope ~facts c key;
      (match (P.parent ctx.product c, on) with
      | Some (parent, _), Some k -> check_key ctx scope ~facts parent k
      | Some (parent, via), None ->
          shape ctx ~ids ~line S4
            "%s is a child of %s: create it as `create %s[...] on <key of its %s>`, so that its \
             parent is fixed when it is created (its own rule then sets %s, in the step that \
             follows)"
            pop (P.name parent) pop (P.name parent) via
      | None, Some _ ->
          report ctx TypeMismatch ~ids ~line "%s has no parent, so `on` has nothing to name" pop
      | None, None -> ());
      let values = created_values ctx scope ~facts c values in
      let step =
        Option.map
          (fun (call : S.step_call) -> (call.call_event, check_call ctx scope ~facts c call))
          then_step
      in
      Some (Created { comp = pop; values; step })

let check_singleton_target ctx scope ~facts name (call : S.step_call) =
  match component ctx name with
  | Some c when not (P.is_population c) ->
      Some
        (Stepped { comp = name; event = call.call_event; args = check_call ctx scope ~facts c call })
  | Some _ ->
      report ctx TypeMismatch ~ids:scope.ids ~line:scope.line
        "%s is a population: step one member (step %s[key] with ...) or every one (step every m in \
         %s with ...)"
        name name name;
      None
  | None ->
      report ctx UnknownName ~ids:scope.ids ~line:scope.line "unknown component %s" name;
      None

let check_every_target ctx scope ~facts ~var ~pop ~on (call : S.step_call) =
  match population ctx scope pop with
  | None -> None
  | Some c ->
      Option.iter
        (fun k ->
          Option.iter
            (fun (parent, _) -> check_key ctx scope ~facts parent k)
            (P.parent ctx.product c))
        on;
      if Option.is_some (find_param scope var) || Option.is_some (component ctx var) then
        report ctx DuplicateDeclaration ~ids:scope.ids ~line:scope.line
          "the member variable %s shadows a param or a component; rename it" var;
      let scope = { scope with bound = (var, pop) :: scope.bound } in
      Some
        (Stepped_every
           { comp = pop; event = call.call_event; args = check_call ctx scope ~facts:[] c call })

let check_action ctx scope ~facts (a : S.action) : target option =
  match a with
  | Create { pop; key; on; values; then_step } ->
      check_create ctx scope ~facts ~pop ~key ~on ~values ~then_step
  | Step { target = Singleton name; call } -> check_singleton_target ctx scope ~facts name call
  | Step { target = Instance (pop, key); call } -> (
      match population ctx scope pop with
      | None -> None
      | Some c ->
          check_key ctx scope ~facts c key;
          Some
            (Stepped
               { comp = pop; event = call.call_event; args = check_call ctx scope ~facts c call }))
  | Step_every { var; pop; on; call } -> check_every_target ctx scope ~facts ~var ~pop ~on call

let check_rule ctx ~addressing_of_event (r : S.rule) =
  let ids = [ r.id ] and line = r.line in
  match S.find_event ctx.product.system r.event with
  | None ->
      report ctx UnknownName ~ids ~line "unknown system event %s%s" r.event
        (Typecheck.suggest r.event
           (List.map (fun (e : S.event) -> e.ev_name) ctx.product.system.events));
      None
  | Some ev ->
      let declared = List.map (fun (p : S.param) -> p.param_name) ev.ev_params in
      if r.params <> declared then
        report ctx SignatureMismatch ~ids ~line
          "%s names its params (%s), but %s declares (%s), in that order" r.id
          (String.concat ", " r.params) r.event (String.concat ", " declared);
      let actions = S.effects_of r in
      let own = addressing_of ctx actions in
      let addressing = addressing_of_event r.event in
      check_scope ctx r actions own;
      let created =
        List.find_map
          (fun (a : S.action) ->
            match a with Create { pop; _ } -> Some pop | Step _ | Step_every _ -> None)
          actions
      in
      let scope =
        {
          ids;
          line;
          params = ev.ev_params;
          bound = [];
          addressed = addressing;
          created;
          in_body = false;
        }
      in
      (* S3: where quantifiers may stand *)
      let parts = match r.guard with Some g -> conjuncts g | None -> [] in
      let is_all = function
        | Quant (All, _, _, _) -> true
        | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
        | Quant (Any, _, _, _)
        | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
            false
      in
      List.iter
        (fun part ->
          match (r.outcome, quantifiers part) with
          | _, [] -> ()
          | S.Effects _, (q, v, p) :: _ ->
              if (not (is_all part)) || q = Any then
                shape ctx ~ids ~line S3
                  "%s's guard uses `%s %s in %s` %s: a rule that changes state may only require \
                   that every member accepts (`all m in P (...)` as a conjunct of its guard), so \
                   that the condition holds for any number of members exactly when it holds for \
                   each"
                  r.id
                  (match q with All -> "all" | Any -> "any")
                  v p
                  (if q = Any then "" else "inside another condition")
          | (S.Reject _ | S.Ignore _), _ -> ())
        parts;
      let lowered_part part = expression ctx scope ~what:(r.id ^ "'s guard") ~expected:TBool part in
      let selection = List.filter (fun p -> quantifiers p = []) parts in
      let acceptance = List.filter (fun p -> quantifiers p <> []) parts in
      let selection = List.map lowered_part selection in
      let acceptance =
        List.map
          (fun part ->
            match quantifiers part with
            | (_, _, pop) :: _ -> (pop, lowered_part part)
            | [] -> invalid_arg "Check_rules.check_rule: an acceptance conjunct has a quantifier")
          acceptance
      in
      let facts = List.fold_left (fun acc e -> meet acc (when_true ctx e)) [] selection in
      let targets = List.filter_map (check_action ctx scope ~facts) actions in
      Some
        {
          source = r;
          selection;
          acceptance;
          selectable =
            (match r.outcome with
            | S.Effects _ -> true
            | S.Reject _ | S.Ignore _ -> acceptance = []);
          addressing = List.map (fun (p, k) -> (p, lower ctx scope k)) addressing;
          targets;
        }

(* S5: the rules of one event address the same instances, so the generic
   product decides which of them applies exactly *)
let event_addressing ctx =
  let by_event = Hashtbl.create 8 in
  List.iter
    (fun (r : S.rule) ->
      if S.changes_state r then
        let own = List.sort_uniq compare (addressing_of ctx (S.effects_of r)) in
        match Hashtbl.find_opt by_event r.event with
        | None -> Hashtbl.replace by_event r.event (r, own)
        | Some ((first : S.rule), addressing) ->
            if addressing <> own then
              shape ctx ~ids:[ r.id ] ~line:r.line S5
                "%s addresses %s but %s, for the same event, addresses %s: the rules of one event \
                 address the same instances, so that which rule applies never depends on instances \
                 the proof does not track"
                r.id
                (match own with
                | [] -> "no instance"
                | a ->
                    String.concat ", "
                      (List.map (fun (p, k) -> Printf.sprintf "%s[%s]" p (show k)) a))
                first.id
                (match addressing with
                | [] -> "none"
                | a ->
                    String.concat ", "
                      (List.map (fun (p, k) -> Printf.sprintf "%s[%s]" p (show k)) a)))
    ctx.product.system.rules;
  fun event -> match Hashtbl.find_opt by_event event with Some (_, a) -> a | None -> []
