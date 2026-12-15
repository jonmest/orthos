module Ts = Transition_system

type bad =
  | Bad_state of (Symbolic.state -> Z3.Expr.expr)
  | Bad_step of (Symbolic.state -> Ts.step -> Z3.Expr.expr)

(* Lemmas over the bound variables of [reach]: variable [j] stands for
   the [j]th term of a state *)
type certificate = { lemmas : Z3.Expr.expr list }

let lemmas cert state =
  List.map (fun l -> Z3.Expr.substitute_vars l (Symbolic.terms state)) cert.lemmas

type outcome = Proved of certificate | Reachable of int | Unknown of string

let default_timeout_ms = 3000
let default_budget_ms = 10_000

let bad_at ts bad state step =
  match bad with
  | Bad_state holds -> [ holds state ]
  | Bad_step holds -> [ Ts.well_formed ts step; holds state step ]

(* --- Checking a certificate --- *)

let params ctx entries =
  let p = Z3.Params.mk_params ctx in
  List.iter
    (fun (name, value) ->
      let key = Z3.Symbol.mk_string ctx name in
      match value with
      | `Int n -> Z3.Params.add_int p key n
      | `Bool b -> Z3.Params.add_bool p key b
      | `Symbol s -> Z3.Params.add_symbol p key (Z3.Symbol.mk_string ctx s))
    entries;
  p

(* A deadline is a wall-clock time; each solver call gets what is left of
   it, so a sequence of calls stays within one budget *)
let after ms = Unix.gettimeofday () +. (float_of_int ms /. 1000.)
let left deadline = max 1 (int_of_float ((deadline -. Unix.gettimeofday ()) *. 1000.))

let unsat sym ~deadline formulas =
  let ctx = Symbolic.context sym in
  let solver = Z3.Solver.mk_solver ctx None in
  Z3.Solver.set_parameters solver (params ctx [ ("timeout", `Int (left deadline)) ]);
  Symbolic.add sym solver formulas;
  match Z3.Solver.check solver [] with UNSATISFIABLE -> true | SATISFIABLE | UNKNOWN -> false

(* The certificate, conjoined with [assumed] and the domain axioms, holds
   in every valid initial state, every branch preserves it, and no bad
   state satisfies it *)
let checks ts ~deadline ~assumed bad cert =
  let sym = Ts.symbolic ts in
  let ctx = Symbolic.context sym in
  let s = Symbolic.fresh_state sym ~tag:"cert" in
  let e = Ts.fresh_step ts ~tag:"cert" in
  let holds st =
    Z3.Boolean.mk_and ctx (Symbolic.domain_axioms sym st @ assumed st @ lemmas cert st)
  in
  let unsat = unsat sym ~deadline in
  unsat [ Ts.init ts s; Z3.Boolean.mk_not ctx (holds s) ]
  && List.for_all
       (fun (b : Ts.branch) ->
         (not (Ts.changes_state b))
         || unsat [ holds s; Ts.well_formed ts e; b.fires; Z3.Boolean.mk_not ctx (holds b.post) ])
       (Ts.branches ts s e)
  && unsat (holds s :: bad_at ts bad s e)

(* --- Reading Spacer's answers --- *)

let ast = Z3.Expr.ast_of_expr
let is_app e = Z3.AST.get_ast_kind (ast e) = Z3enums.APP_AST
let is_app_of decl e = is_app e && Z3.FuncDecl.equal (Z3.Expr.get_func_decl e) decl

let conjuncts phi =
  let phi = Z3.Expr.simplify phi None in
  if Z3.Boolean.is_and phi then Z3.Expr.get_args phi
  else if Z3.Boolean.is_true phi then []
  else [ phi ]

(* The interpretation of [reach] in the answer to an unsatisfiable query
   (with slicing off, so that the answer has one):
   a quantified definition [forall xs. reach(xs) = phi(xs)], possibly
   among others. [phi] is returned over positional variables. *)
let rec definition ctx reach answer =
  let a = ast answer in
  if Z3.AST.is_quantifier a then
    let body = Z3.Quantifier.get_body (Z3.Quantifier.quantifier_of_expr answer) in
    match (Z3.Boolean.is_eq body, Z3.Expr.get_args body) with
    | true, [ lhs; rhs ] when is_app_of reach lhs ->
        let args = Z3.Expr.get_args lhs in
        let positional = Array.make (List.length args) None in
        List.iteri
          (fun j arg ->
            if Z3.AST.is_var (ast arg) then
              let i = Z3.Quantifier.get_index arg in
              if i < Array.length positional then
                positional.(i) <- Some (Z3.Quantifier.mk_bound ctx j (Z3.Expr.get_sort arg)))
          args;
        if Array.for_all Option.is_some positional then
          Some (Z3.Expr.substitute_vars rhs (Array.to_list (Array.map Option.get positional)))
        else None
    | _ -> None
  else if Z3.Boolean.is_and answer then
    List.find_map (definition ctx reach) (Z3.Expr.get_args answer)
  else None

(* An answer that does not define [reach] leaves it unconstrained: the
   bad states are excluded whatever is reachable (the check confirms it) *)
let certificate ctx fp reach =
  Option.map
    (fun answer ->
      match definition ctx reach answer with
      | Some phi -> { lemmas = conjuncts phi }
      | None -> { lemmas = [] })
    (Z3.Fixedpoint.get_answer fp)

(* The number of steps of the path a derivation of a satisfiable query
   describes: each state of the path is the conclusion of one
   hyper-resolution step deriving [reach] *)
let derivation_steps reach answer =
  let memo = Hashtbl.create 64 in
  let rec states e =
    let id = Z3.AST.get_id (ast e) in
    match Hashtbl.find_opt memo id with
    | Some n -> n
    | None ->
        let n =
          if is_app e then
            let args = Z3.Expr.get_args e in
            let below = List.fold_left (fun m a -> max m (states a)) 0 args in
            let concludes_reach =
              Z3.FuncDecl.get_decl_kind (Z3.Expr.get_func_decl e) = Z3enums.OP_PR_HYPER_RESOLVE
              && match List.rev args with last :: _ -> is_app_of reach last | [] -> false
            in
            if concludes_reach then below + 1 else below
          else 0
        in
        Hashtbl.add memo id n;
        n
  in
  match states answer with 0 -> None | n -> Some (n - 1)

(* --- Solving --- *)

(* The uninterpreted constants of a formula other than the [relations],
   each once, in the order first met (quantified bodies included) *)
let constants ~relations phi =
  let seen = Hashtbl.create 64 in
  let found = ref [] in
  let rec go e =
    let a = ast e in
    let id = Z3.AST.get_id a in
    if not (Hashtbl.mem seen id) then (
      Hashtbl.add seen id ();
      if Z3.AST.is_quantifier a then
        go (Z3.Quantifier.get_body (Z3.Quantifier.quantifier_of_expr e))
      else if is_app e then
        let decl = Z3.Expr.get_func_decl e in
        if
          Z3.Expr.get_num_args e = 0
          && Z3.FuncDecl.get_decl_kind decl = Z3enums.OP_UNINTERPRETED
          && not (List.exists (Z3.FuncDecl.equal decl) relations)
        then found := e :: !found
        else List.iter go (Z3.Expr.get_args e))
  in
  go phi;
  List.rev !found

let reason_of ~timeout_ms = function
  | "canceled" | "timeout" -> Printf.sprintf "timed out after %d ms" timeout_ms
  | reason -> reason

let solve ts ~timeout_ms ~deadline bad =
  let sym = Ts.symbolic ts in
  let ctx = Symbolic.context sym in
  let s = Symbolic.fresh_state sym ~tag:"chc" in
  let e = Ts.fresh_step ts ~tag:"chc" in
  let vars = Symbolic.terms s in
  let bool = Z3.Boolean.mk_sort ctx in
  let reach = Z3.FuncDecl.mk_fresh_func_decl ctx "reach" (List.map Z3.Expr.get_sort vars) bool in
  let error = Z3.FuncDecl.mk_fresh_func_decl ctx "error" [] bool in
  (* Z3 4.15's equality propagation in Spacer corrupts memory in conflict
     resolution on CHCs with String/Seq state variables. *)
  let has_string_var = List.exists (fun v -> Z3.Seq.is_string_sort ctx (Z3.Expr.get_sort v)) vars in
  let fp = Z3.Fixedpoint.mk_fixedpoint ctx in
  Z3.Fixedpoint.set_parameters fp
    (params ctx
       [
         ("engine", `Symbol "spacer");
         ("timeout", `Int (left deadline));
         (* Global guidance generalises lemmas across counts, which finds
            invariants such as parity instead of enumerating values *)
         ("spacer.global", `Bool true);
         ("spacer.eq_prop", `Bool (not has_string_var));
         ("spacer.use_inductive_generalizer", `Bool (not has_string_var));
         (* Inlining rules merges steps, so a derivation would describe a
            path with fewer steps than it has; slicing can leave [reach]
            out of the answer altogether *)
         ("xform.inline_linear", `Bool false);
         ("xform.inline_eager", `Bool false);
         ("xform.slice", `Bool false);
       ]);
  Z3.Fixedpoint.register_relation fp reach;
  Z3.Fixedpoint.register_relation fp error;
  (* Every constant of a clause is one of its variables: the state's and
     the step's, and any other the conditions introduce (such as the
     values a migration's host computes, or the old entity a migrated
     initial state comes from), which are thereby existential in the body *)
  (* A call's value in a clause is one its contract allows *)
  let rule body head =
    let body = body @ Symbolic.contracts sym (head :: body) in
    let clause = Z3.Boolean.mk_implies ctx (Z3.Boolean.mk_and ctx body) head in
    Z3.Fixedpoint.add_rule fp
      (match constants ~relations:[ reach; error ] clause with
      | [] -> clause
      | bound ->
          Z3.Quantifier.expr_of_quantifier
            (Z3.Quantifier.mk_forall_const ctx bound clause None [] [] None None))
      None
  in
  let reach_of st = Z3.FuncDecl.apply reach (Symbolic.terms st) in
  rule [ Ts.init ts s ] (reach_of s);
  List.iter
    (fun (b : Ts.branch) ->
      if Ts.changes_state b then rule [ reach_of s; Ts.well_formed ts e; b.fires ] (reach_of b.post))
    (Ts.branches ts s e);
  rule (reach_of s :: bad_at ts bad s e) (Z3.FuncDecl.apply error []);
  match Z3.Fixedpoint.query_r fp [ error ] with
  | UNSATISFIABLE -> (
      match certificate ctx fp reach with
      (* The check gets an allowance of its own: Spacer may have used
         most of the deadline, and a sound invariant must not fail its
         check for want of time *)
      | Some cert when checks ts ~deadline:(after timeout_ms) ~assumed:(fun _ -> []) bad cert ->
          Proved cert
      | Some _ -> Unknown "Spacer's invariant did not pass the independent check"
      | None -> Unknown "Spacer's invariant could not be read back")
  | SATISFIABLE -> (
      match Option.bind (Z3.Fixedpoint.get_answer fp) (fun a -> derivation_steps reach a) with
      | Some n -> Reachable n
      | None -> Unknown "Spacer's counterexample could not be read back")
  | UNKNOWN -> Unknown (reason_of ~timeout_ms (Z3.Fixedpoint.get_reason_unknown fp))

let of_lemmas ts lemmas_of =
  let sym = Ts.symbolic ts in
  let ctx = Symbolic.context sym in
  let s = Symbolic.fresh_state sym ~tag:"of" in
  let consts = Symbolic.terms s in
  let bound = List.mapi (fun j c -> Z3.Quantifier.mk_bound ctx j (Z3.Expr.get_sort c)) consts in
  { lemmas = List.map (fun l -> Z3.Expr.substitute l consts bound) (lemmas_of s) }

(* Each lemma once *)
let conjoin certs =
  {
    lemmas =
      List.fold_left
        (fun acc l -> if List.exists (Z3.Expr.equal l) acc then acc else acc @ [ l ])
        []
        (List.concat_map (fun c -> c.lemmas) certs);
  }

(* Certificates that are each inductive on their own form an inductive
   conjunction, so only whether it excludes the bad states needs checking *)
let excludes ts ~deadline bad cert =
  let sym = Ts.symbolic ts in
  let s = Symbolic.fresh_state sym ~tag:"known" in
  let e = Ts.fresh_step ts ~tag:"known" in
  unsat sym ~deadline (Symbolic.domain_axioms sym s @ lemmas cert s @ bad_at ts bad s e)

let by_lemmas ts ~timeout_ms certs bad =
  let known = conjoin certs in
  if excludes ts ~deadline:(after timeout_ms) bad known then Some known else None

let prove ts ~timeout_ms ?(known = []) bad =
  let deadline = after timeout_ms in
  let known = conjoin known in
  (* With no lemmas, the bad states may still be excluded outright: no
     rule can do what the property forbids *)
  if excludes ts ~deadline bad known then Proved known
  else
    (* Z3 signals a timeout, and a theory Spacer does not support, as an
       exception *)
    try solve ts ~timeout_ms ~deadline bad
    with Z3.Error reason -> Unknown (reason_of ~timeout_ms reason)

(* --- Minimizing --- *)

(* The lemmas (by index) a query needs: each lemma is tracked by a literal,
   and the unsat core names the ones the refutation used. [None] when the
   query is satisfiable or Z3 gives up. *)
let needed sym ~deadline ~background lemmas goal =
  let ctx = Symbolic.context sym in
  let solver = Z3.Solver.mk_solver ctx None in
  Z3.Solver.set_parameters solver (params ctx [ ("timeout", `Int (left deadline)) ]);
  Symbolic.add sym solver (goal @ background);
  let literals =
    List.mapi
      (fun i lemma ->
        let literal =
          Z3.Expr.mk_fresh_const ctx (Printf.sprintf "lemma%d" i) (Z3.Boolean.mk_sort ctx)
        in
        Symbolic.add sym solver [ Z3.Boolean.mk_implies ctx literal lemma ];
        (literal, i))
      lemmas
  in
  match Z3.Solver.check solver (List.map fst literals) with
  | UNSATISFIABLE ->
      let core = Z3.Solver.get_unsat_core solver in
      Some
        (List.filter_map
           (fun (literal, i) -> if List.exists (Z3.Expr.equal literal) core then Some i else None)
           literals)
  | SATISFIABLE | UNKNOWN -> None

(* The lemmas the proof needs: those excluding the bad states, closed
   under what preserving each of them (and [goal]) needs *)
let inductive_core ts ~deadline ~inductive ~goal bad cert =
  let sym = Ts.symbolic ts in
  let ctx = Symbolic.context sym in
  let s = Symbolic.fresh_state sym ~tag:"core" in
  let e = Ts.fresh_step ts ~tag:"core" in
  let pre = lemmas cert s in
  let background = Symbolic.domain_axioms sym s @ inductive s @ goal s in
  let needed = needed sym ~deadline ~background pre in
  let branches = List.filter Ts.changes_state (Ts.branches ts s e) in
  (* Preserving one property needs these lemmas in the pre-state *)
  let preserving property =
    List.fold_left
      (fun acc (b : Ts.branch) ->
        match
          (acc, needed [ Ts.well_formed ts e; b.fires; Z3.Boolean.mk_not ctx (property b.post) ])
        with
        | Some acc, Some is -> Some (List.sort_uniq compare (acc @ is))
        | _, None | None, _ -> None)
      (Some []) branches
  in
  let lemma i st = List.nth (lemmas cert st) i in
  let rec close kept = function
    | [] -> Some kept
    | i :: rest -> (
        match preserving (lemma i) with
        | None -> None
        | Some is ->
            let fresh = List.filter (fun j -> not (List.mem j kept)) is in
            close (kept @ fresh) (rest @ fresh))
  in
  let goal_needs =
    List.fold_left
      (fun acc g ->
        match (acc, preserving (fun st -> List.nth (goal st) g)) with
        | Some acc, Some is -> Some (acc @ is)
        | _, None | None, _ -> None)
      (Some [])
      (List.init (List.length (goal s)) Fun.id)
  in
  match (needed (bad_at ts bad s e), goal_needs) with
  | Some safe, Some for_goal ->
      let start = List.sort_uniq compare (safe @ for_goal) in
      Option.map
        (fun kept -> { lemmas = List.filteri (fun i _ -> List.mem i kept) cert.lemmas })
        (close start start)
  | None, _ | _, None -> None

(* A lemma (or a disjunct of one) goes when the background and the other
   lemmas make it redundant, so the conjunction with the background stays
   equivalent. Lemmas are kept over positional variables; [at]
   instantiates one in a state for the checks. *)
let drop_redundant ts ~deadline ~assumed cert =
  let sym = Ts.symbolic ts in
  let ctx = Symbolic.context sym in
  let s = Symbolic.fresh_state sym ~tag:"min" in
  let at lemma = Z3.Expr.substitute_vars lemma (Symbolic.terms s) in
  let background = Symbolic.domain_axioms sym s @ assumed s in
  let implied lemma ~by =
    unsat sym ~deadline (background @ List.map at by @ [ Z3.Boolean.mk_not ctx (at lemma) ])
  in
  let rec drop kept = function
    | [] -> List.rev kept
    | lemma :: rest ->
        if implied lemma ~by:(kept @ rest) then drop kept rest else drop (lemma :: kept) rest
  in
  let disjunction = function [ d ] -> d | ds -> Z3.Boolean.mk_or ctx ds in
  (* The disjuncts of a lemma that the others cannot do without *)
  let prune lemma others =
    if not (Z3.Boolean.is_or lemma) then lemma
    else
      let rec go kept = function
        | [] -> List.rev kept
        | d :: rest ->
            let without = List.rev_append kept rest in
            if without <> [] && implied (disjunction without) ~by:(lemma :: others) then
              go kept rest
            else go (d :: kept) rest
      in
      disjunction (go [] (Z3.Expr.get_args lemma))
  in
  let rec prune_all before = function
    | [] -> List.rev before
    | lemma :: rest -> prune_all (prune lemma (before @ rest) :: before) rest
  in
  { lemmas = prune_all [] (drop [] cert.lemmas) }

let minimize ts ~timeout_ms ~inductive ~goal bad cert =
  let deadline = after timeout_ms in
  let assumed st = inductive st @ goal st in
  let core = Option.value (inductive_core ts ~deadline ~inductive ~goal bad cert) ~default:cert in
  let reduced = drop_redundant ts ~deadline ~assumed core in
  if checks ts ~deadline ~assumed bad reduced then Some reduced else None
