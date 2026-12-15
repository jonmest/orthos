open Ears.Ast
open Smt
module Ts = Transition_system

type summary = { events_checked : int; branches_checked : int }

type failure =
  | Parse_error of string
  | Structural_mismatch of string
  | Divergence of { event : string; aspect : string; witness : Ears.Finding.witness option }
  | Unknown of { event : string; aspect : string; reason : string }

let string_of_failure = function
  | Parse_error msg -> "parse error in generated step(): " ^ msg
  | Structural_mismatch msg -> "structural mismatch: " ^ msg
  | Divergence { event; aspect; witness } ->
      let w =
        match witness with
        | None -> ""
        | Some pairs ->
            "\n  witness: "
            ^ String.concat ", "
                (List.map (fun (k, v) -> k ^ " = " ^ Ears.Finding.string_of_value v) pairs)
      in
      Printf.sprintf "divergence on event %s (%s)%s" event aspect w
  | Unknown { event; aspect; reason } ->
      Printf.sprintf "Z3 returned unknown on event %s (%s): %s" event aspect reason

(* Undo Codegen.Ts.ts_field: "tag_" -> "tag" when the spec declares a
   field/param named "tag", and a lowerCamelCase property back to its spec
   name. *)
let unescape_ts_field known name =
  if List.mem name known then name
  else if name = "tag_" && List.mem "tag" known then "tag"
  else
    match List.find_opt (fun k -> Ears.Case.lower_camel k = name) known with
    | Some k -> k
    | None -> name

let resolve_checked_fn (spec : spec) name =
  List.find_opt
    (fun (f : fn_decl) ->
      (* the names Codegen.Ts_names.checked_name and the Rust and OCaml backends give it *)
      f.fn_name = name
      || "checked" ^ Ears.Case.upper_camel f.fn_name = name
      || "checked_" ^ f.fn_name = name)
    spec.fns

(* --- Lifting Core_ir.expr to Ears.Ast.expr using spec types --- *)

type lift_env = { spec : spec; event_params : (string * ty) list }

let field_ty env name = List.assoc_opt name env.spec.fields
let param_ty env name = List.assoc_opt name env.event_params

let config_name env name =
  unescape_ts_field (List.map (fun (c : config_decl) -> c.config_name) env.spec.configs) name

let config_ty env name =
  let name = config_name env name in
  List.find_map
    (fun (c : config_decl) -> if c.config_name = name then Some c.config_ty else None)
    env.spec.configs

let rec infer_ty env (e : Core_ir.expr) : ty option =
  match e with
  | Core_ir.StateTag -> Some (TState env.spec.domain)
  | Core_ir.StateField f ->
      let f = unescape_ts_field (List.map fst env.spec.fields) f in
      field_ty env f
  | Core_ir.EventParam p ->
      let p = unescape_ts_field (List.map fst env.event_params) p in
      param_ty env p
  | Core_ir.ConfigVar c -> config_ty env c
  | Core_ir.IntLit _ -> Some TInt
  | Core_ir.BoolLit _ -> Some TBool
  | Core_ir.StringLit _ -> None
  | Core_ir.Index (m, _) -> (
      match Option.map erase (infer_ty env m) with
      | Some (TMap (_, vt)) -> Some vt
      | Some (TInt | TBool | TString | TState _ | TSet _ | TRef _ | TEnum _ | TNamed _) | None ->
          None)
  | Core_ir.MapUpdate (m, _, _) -> infer_ty env m
  | Core_ir.SetIncludes _ -> Some TBool
  | Core_ir.SetAdd (s, _) | Core_ir.SetRemove (s, _) -> infer_ty env s
  | Core_ir.PureCall (fn, _) ->
      Option.map (fun (f : fn_decl) -> f.fn_result) (resolve_checked_fn env.spec fn)
  | Core_ir.Not _ -> Some TBool
  | Core_ir.BinOp ((Eq | Neq | Lt | Lte | Gt | Gte | And | Or), _, _) -> Some TBool
  | Core_ir.BinOp ((Add | Sub | Mul | Div | Mod), _, _) -> Some TInt
  | Core_ir.NextStateRef -> None

let lift_string_as_ty ty s =
  match Option.map erase ty with
  | Some (TState _) -> Ok (StateLit s)
  | Some (TEnum e) -> Ok (EnumLit (e, s))
  | Some (TRef alias) -> Ok (QualState (alias, s))
  | Some (TInt | TBool | TString | TSet _ | TMap _ | TNamed _) | None -> Ok (StringLit s)

let lift_binop : Core_ir.binop -> Ears.Ast.binop = function
  | Core_ir.Eq -> Eq
  | Core_ir.Neq -> Neq
  | Core_ir.Lt -> Lt
  | Core_ir.Lte -> Lte
  | Core_ir.Gt -> Gt
  | Core_ir.Gte -> Gte
  | Core_ir.And -> And
  | Core_ir.Or -> Or
  | Core_ir.Add -> Add
  | Core_ir.Sub -> Sub
  | Core_ir.Mul -> Mul
  | Core_ir.Div -> Div
  | Core_ir.Mod -> Mod

(* Key type, value type and whether the values are references (status maps) of the map [m] *)
let map_shape env m =
  match Option.map erase (infer_ty env m) with
  | Some (TMap (k_ty, v_ty)) ->
      let is_ref =
        match erase v_ty with
        | TRef _ -> true
        | TInt | TBool | TString | TState _ | TSet _ | TMap _ | TEnum _ | TNamed _ -> false
      in
      (Some k_ty, Some v_ty, is_ref)
  | Some (TInt | TBool | TString | TState _ | TSet _ | TRef _ | TEnum _ | TNamed _) | None ->
      (None, None, false)

(* The element type a set operation on [s] expects *)
let set_element_ty env s =
  match Option.map erase (infer_ty env s) with
  | Some (TSet t) -> Some t
  | Some (TInt | TBool | TString | TState _ | TMap _ | TRef _ | TEnum _ | TNamed _) | None -> None

let rec lift_expr env ?expected_ty (e : Core_ir.expr) : (Ears.Ast.expr, string) result =
  match e with
  | Core_ir.StateTag -> Ok (Var state_field)
  | Core_ir.StateField f ->
      let f = unescape_ts_field (List.map fst env.spec.fields) f in
      if List.mem_assoc f env.spec.fields then Ok (Var f)
      else Error (Printf.sprintf "unknown state field %S in generated step()" f)
  | Core_ir.EventParam p ->
      let p = unescape_ts_field (List.map fst env.event_params) p in
      if List.mem_assoc p env.event_params then Ok (Var p)
      else Error (Printf.sprintf "unknown event param %S in generated step()" p)
  | Core_ir.ConfigVar c ->
      let name = config_name env c in
      if Option.is_some (config_ty env c) then Ok (Var name)
      else Error (Printf.sprintf "unknown config %S in generated step()" c)
  | Core_ir.IntLit n -> Ok (IntLit n)
  | Core_ir.BoolLit b -> Ok (BoolLit b)
  | Core_ir.StringLit s -> lift_string_as_ty expected_ty s
  | Core_ir.Not inner -> Result.map (fun x -> Not x) (lift_expr env ~expected_ty:TBool inner)
  | Core_ir.Index (m, k) -> lift_index env m k
  | Core_ir.MapUpdate (m, k, v) -> lift_map_update env m k v
  | Core_ir.SetIncludes (s, elem) ->
      let et =
        match Option.map erase (infer_ty env s) with
        | Some (TSet t) -> Some t
        | Some (TMap (k_ty, _)) -> Some k_ty
        | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _) | None -> None
      in
      Result.bind (lift_expr env s) (fun ls ->
          Result.map (fun le -> In (le, ls)) (lift_expr env ?expected_ty:et elem))
  | Core_ir.SetAdd (s, elem) -> lift_set_call env "add" s elem
  | Core_ir.SetRemove (s, elem) -> lift_set_call env "remove" s elem
  | Core_ir.PureCall (ts_fn, args) -> lift_pure_call env ts_fn args
  | Core_ir.BinOp (((Eq | Neq) as op), l, r) ->
      let lt = infer_ty env l in
      let rt = infer_ty env r in
      let exp_l = match lt with Some _ -> lt | None -> rt in
      let exp_r = match rt with Some _ -> rt | None -> lt in
      Result.bind (lift_expr env ?expected_ty:exp_l l) (fun ll ->
          Result.map (fun lr -> BinOp (lift_binop op, ll, lr)) (lift_expr env ?expected_ty:exp_r r))
  | Core_ir.BinOp (((Lt | Lte | Gt | Gte | And | Or | Add | Sub | Mul | Div | Mod) as op), l, r) ->
      Result.bind (lift_expr env l) (fun ll ->
          Result.map (fun lr -> BinOp (lift_binop op, ll, lr)) (lift_expr env r))
  | Core_ir.NextStateRef -> Error "unexpected nextState reference inside expression"

and lift_index env m k =
  let kt, _, is_ref_map = map_shape env m in
  Result.bind (lift_expr env m) (fun lm ->
      Result.map
        (fun lk ->
          let idx = Index (lm, lk) in
          if is_ref_map then FieldAccess (idx, state_field) else idx)
        (lift_expr env ?expected_ty:kt k))

and lift_map_update env m k v =
  let kt, vt, is_ref_map = map_shape env m in
  let fn = if is_ref_map then "set_status" else "put" in
  Result.bind (lift_expr env m) (fun lm ->
      Result.bind (lift_expr env ?expected_ty:kt k) (fun lk ->
          Result.map (fun lv -> Call (fn, [ lm; lk; lv ])) (lift_expr env ?expected_ty:vt v)))

and lift_set_call env fn s elem =
  let et = set_element_ty env s in
  Result.bind (lift_expr env s) (fun ls ->
      Result.map (fun le -> Call (fn, [ ls; le ])) (lift_expr env ?expected_ty:et elem))

and lift_pure_call env ts_fn args =
  match resolve_checked_fn env.spec ts_fn with
  | None -> Error (Printf.sprintf "unknown pure function wrapper %S in generated step()" ts_fn)
  | Some f ->
      if List.length args <> List.length f.fn_params then
        Error (Printf.sprintf "arity mismatch calling %s" f.fn_name)
      else
        let lifted =
          List.map2 (fun (_, pty) a -> lift_expr env ~expected_ty:pty a) f.fn_params args
        in
        let rec seq acc = function
          | [] -> Ok (List.rev acc)
          | Ok x :: rest -> seq (x :: acc) rest
          | Error e :: _ -> Error e
        in
        Result.map (fun la -> Call (f.fn_name, la)) (seq [] lifted)

(* --- Equivalence checking --- *)

type outcome_key =
  | KUnhandled
  | KTransitioned of string
  | KRejected of string * string
  | KIgnored of string * string

let spec_outcome_key (r : rule option) =
  match r with
  | None -> KUnhandled
  | Some { id; kind = EventDriven { outcome = Transition _; _ }; _ } -> KTransitioned id
  | Some { id; kind = EventDriven { outcome = Reject reason; _ }; _ } -> KRejected (id, reason)
  | Some { id; kind = EventDriven { outcome = Ignore reason; _ }; _ } -> KIgnored (id, reason)
  | Some { kind = Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _; _ } -> KUnhandled

let gen_outcome_key = function
  | Core_ir.Transitioned { rule; _ } -> KTransitioned rule
  | Core_ir.Rejected { rule; reason } -> KRejected (rule, reason)
  | Core_ir.Ignored { rule; reason } -> KIgnored (rule, reason)

(* Build an ITE chain selecting the first matching branch's value. *)
let ite_chain ctx branches default =
  List.fold_right (fun (cond, value) acc -> Z3.Boolean.mk_ite ctx cond value acc) branches default

(* Read a readable witness of [(state, event params)] from a Z3 model. *)
let read_witness sym s e ev model =
  let state_w = Symbolic.read_state sym model s ~candidates:(fun _ -> []) in
  let param_decls =
    match find_signature ev (Symbolic.spec sym).events with
    | Some sig_ -> sig_.sig_params
    | None -> []
  in
  let params = Ts.params_of e ev in
  let param_w =
    List.filter_map
      (fun (pname, pty) ->
        match List.assoc_opt pname params with
        | Some z -> Some (ev ^ "." ^ pname, Symbolic.read_value sym model pty z)
        | None -> None)
      param_decls
  in
  state_w @ param_w

let check_unsat sym s e ev ~aspect formulas =
  let ctx = Symbolic.context sym in
  let solver = Z3.Solver.mk_solver ctx None in
  Symbolic.add sym solver formulas;
  match Z3.Solver.check solver [] with
  | Z3.Solver.UNSATISFIABLE -> Ok ()
  | Z3.Solver.SATISFIABLE ->
      let witness = Option.map (read_witness sym s e ev) (Z3.Solver.get_model solver) in
      Error (Divergence { event = ev; aspect; witness })
  | Z3.Solver.UNKNOWN ->
      Error (Unknown { event = ev; aspect; reason = Z3.Solver.get_reason_unknown solver })

let command_param_tys (spec : spec) cmd_name =
  match find_signature cmd_name spec.commands with Some s -> s.sig_params | None -> []

let ( let* ) = Result.bind

(* What the checks of one event share: the spec and the generated step on one symbolic input *)
type event_check = {
  sym : Symbolic.t;
  ts : Ts.t;
  spec : spec;
  env : lift_env;
  ev : string;
  s : Symbolic.state;
  e : Ts.step;
  params : Symbolic.params;
  base_assumptions : Z3.Expr.expr list;
  id_of : outcome_key -> Z3.Expr.expr;  (** outcomes interned as integers for Z3 comparison *)
  unhandled_id : Z3.Expr.expr;
  spec_guards : (rule * Z3.Expr.expr) list;  (** the event's rules, in rule order, with guards *)
  spec_outcome_z : Z3.Expr.expr;
}

(* A generated branch with its guard and the state it leads to *)
type generated_branch = Core_ir.branch * Z3.Expr.expr * Symbolic.state

let make_event_check sym ts (spec : spec) ev =
  let ctx = Symbolic.context sym in
  let event_params =
    match find_signature ev spec.events with Some s -> s.sig_params | None -> []
  in
  let env = { spec; event_params } in
  let s = Symbolic.fresh_state sym ~tag:"tv" in
  let e = Ts.fresh_step ts ~tag:"tv" in
  let params = Ts.params_of e ev in
  let base_assumptions =
    Ts.event_is ts e ev :: Ts.well_formed ts e :: Symbolic.domain_axioms sym s
  in
  let key_ids = Hashtbl.create 16 in
  let id_of key =
    let id =
      match Hashtbl.find_opt key_ids key with
      | Some i -> i
      | None ->
          let i = Hashtbl.length key_ids in
          Hashtbl.add key_ids key i;
          i
    in
    Z3.Arithmetic.Integer.mk_numeral_i ctx id
  in
  let unhandled_id = id_of KUnhandled in
  let spec_rules =
    List.filter
      (fun (r : rule) ->
        match r.kind with
        | EventDriven { event; _ } -> event = ev
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> false)
      spec.rules
  in
  let spec_guards = List.map (fun (r : rule) -> (r, Ts.guard ts s e r.id)) spec_rules in
  let spec_outcome_z =
    ite_chain ctx
      (List.map (fun (r, g) -> (g, id_of (spec_outcome_key (Some r)))) spec_guards)
      unhandled_id
  in
  {
    sym;
    ts;
    spec;
    env;
    ev;
    s;
    e;
    params;
    base_assumptions;
    id_of;
    unhandled_id;
    spec_guards;
    spec_outcome_z;
  }

(* The step's input and state satisfy the assumptions and [formulas]: unsatisfiable when the
   generated code agrees with the spec *)
let unsat ec ~aspect formulas =
  check_unsat ec.sym ec.s ec.e ec.ev ~aspect (ec.base_assumptions @ formulas)

let sequence results =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | Ok x :: tl -> go (x :: acc) tl
    | Error msg :: _ -> Error msg
  in
  go [] results

(* Lift a generated branch into a Z3 guard and next state *)
let lift_branch ec (b : Core_ir.branch) : (generated_branch, failure) result =
  match lift_expr ec.env ~expected_ty:TBool b.guard with
  | Error msg -> Error (Structural_mismatch (Printf.sprintf "event %s guard: %s" ec.ev msg))
  | Ok guard_ast -> (
      let guard_z = Symbolic.lower ec.sym ec.s ec.params guard_ast in
      match b.outcome with
      | Core_ir.Rejected _ | Core_ir.Ignored _ -> Ok (b, guard_z, ec.s)
      | Core_ir.Transitioned { target_state; updates; _ } -> (
          let target = match target_state with Some st -> Goto st | None -> Stay in
          let lifted_updates =
            List.map
              (fun (ts_f, expr) ->
                let f = unescape_ts_field (List.map fst ec.spec.fields) ts_f in
                let expected_ty = field_ty ec.env f in
                Result.map (fun le -> (f, le)) (lift_expr ec.env ?expected_ty expr))
              updates
          in
          match sequence lifted_updates with
          | Error msg ->
              Error (Structural_mismatch (Printf.sprintf "event %s update: %s" ec.ev msg))
          | Ok ast_updates ->
              Ok (b, guard_z, Symbolic.update ec.sym ec.s ec.params ~target ast_updates)))

let lift_branches ec branches =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | b :: rest ->
        let* lifted = lift_branch ec b in
        go (lifted :: acc) rest
  in
  go [] branches

(* 1. Same outcome and rule on every input *)
let check_outcomes ec (gen_branches : generated_branch list) =
  let ctx = Symbolic.context ec.sym in
  let gen_outcome_z =
    ite_chain ctx
      (List.map
         (fun ((b : Core_ir.branch), g, _) -> (g, ec.id_of (gen_outcome_key b.outcome)))
         gen_branches)
      ec.unhandled_id
  in
  unsat ec ~aspect:"outcome/rule mismatch"
    [ Z3.Boolean.mk_not ctx (Z3.Boolean.mk_eq ctx ec.spec_outcome_z gen_outcome_z) ]

(* 2. Same next state on every state field *)
let check_next_states ec (gen_branches : generated_branch list) =
  let ctx = Symbolic.context ec.sym in
  let { sym; ts; spec; s; e; spec_guards; _ } = ec in
  let spec_post_of term_of =
    ite_chain ctx
      (List.map (fun (r, g) -> (g, term_of (Ts.post ts s e r.id))) spec_guards)
      (term_of s)
  in
  let gen_post_of term_of =
    ite_chain ctx (List.map (fun (_, g, post_s) -> (g, term_of post_s)) gen_branches) (term_of s)
  in
  let payload_states field =
    List.filter_map
      (fun (st_name, ps) -> if List.mem_assoc field ps then Some st_name else None)
      spec.payloads
  in
  let spec_next_status = spec_post_of Symbolic.status in
  let gen_next_status = gen_post_of Symbolic.status in
  let status_diff = Z3.Boolean.mk_not ctx (Z3.Boolean.mk_eq ctx spec_next_status gen_next_status) in
  let field_diffs =
    List.concat_map
      (fun (fname, _) ->
        if fname = state_field then []
        else
          let relevant =
            match payload_states fname with
            | [] -> Z3.Boolean.mk_true ctx
            | sts ->
                Z3.Boolean.mk_or ctx
                  (List.map
                     (fun st -> Z3.Boolean.mk_eq ctx spec_next_status (Symbolic.state_value sym st))
                     sts)
          in
          let n_terms = List.length (Symbolic.field_terms s fname) in
          List.init n_terms (fun idx ->
              let nth st = List.nth (Symbolic.field_terms st fname) idx in
              let diff =
                Z3.Boolean.mk_not ctx (Z3.Boolean.mk_eq ctx (spec_post_of nth) (gen_post_of nth))
              in
              Z3.Boolean.mk_and ctx [ relevant; diff ]))
      spec.fields
  in
  unsat ec ~aspect:"next-state mismatch" [ Z3.Boolean.mk_or ctx (status_diff :: field_diffs) ]

(* One argument of a command: the spec's and the generated expression agree *)
let check_command_arg ec (r : rule) (sc : command_emit) sig_params idx sa ga =
  let ctx = Symbolic.context ec.sym in
  let expected_ty =
    if idx < List.length sig_params then Some (snd (List.nth sig_params idx)) else None
  in
  match lift_expr ec.env ?expected_ty ga with
  | Error msg ->
      Error
        (Structural_mismatch
           (Printf.sprintf "rule %s command %s arg %d: %s" r.id sc.cmd_name idx msg))
  | Ok ga_ast ->
      let z_spec = Symbolic.lower ec.sym ec.s ec.params sa in
      let z_gen = Symbolic.lower ec.sym ec.s ec.params ga_ast in
      let diff = Z3.Boolean.mk_not ctx (Z3.Boolean.mk_eq ctx z_spec z_gen) in
      unsat ec
        ~aspect:(Printf.sprintf "command %s arg %d mismatch in %s" sc.cmd_name idx r.id)
        [ Ts.fires ec.ts ec.s ec.e r.id; diff ]

(* One command: the same name and arguments (the persisted state is not an argument) *)
let check_command ec (r : rule) (sc : command_emit) (gc : Core_ir.cmd) =
  if sc.cmd_name <> gc.cmd_tag then
    Error
      (Structural_mismatch
         (Printf.sprintf "rule %s: expected command %s, got %s" r.id sc.cmd_name gc.cmd_tag))
  else
    let sig_params = command_param_tys ec.spec sc.cmd_name in
    let gen_fields_no_persist =
      List.filter (fun (k, v) -> not (k = "state" && v = Core_ir.NextStateRef)) gc.cmd_fields
    in
    if List.length sc.cmd_args <> List.length gen_fields_no_persist then
      Error
        (Structural_mismatch
           (Printf.sprintf "rule %s command %s: arg count mismatch (%d vs %d)" r.id sc.cmd_name
              (List.length sc.cmd_args)
              (List.length gen_fields_no_persist)))
    else
      let rec check_args idx = function
        | [], [] -> Ok ()
        | sa :: sas, (_, ga) :: gas ->
            let* () = check_command_arg ec r sc sig_params idx sa ga in
            check_args (idx + 1) (sas, gas)
        | [], _ :: _ | _ :: _, [] ->
            invalid_arg "Equiv.check_command: argument lists differ in length (checked above)"
      in
      check_args 0 (sc.cmd_args, gen_fields_no_persist)

(* A transitioned rule: the generated branch with its id emits the same commands *)
let check_rule_commands ec (gen_branches : generated_branch list) (r : rule) spec_cmds =
  let matching =
    List.find_opt
      (fun ((b : Core_ir.branch), _, _) ->
        match b.outcome with
        | Core_ir.Transitioned { rule; _ } -> rule = r.id
        | Core_ir.Rejected _ | Core_ir.Ignored _ -> false)
      gen_branches
  in
  match matching with
  | None ->
      (* Rule may be dead/unreachable; check if it can ever fire. *)
      unsat ec
        ~aspect:(Printf.sprintf "missing branch for %s" r.id)
        [ Ts.fires ec.ts ec.s ec.e r.id ]
  | Some (b, _, _) ->
      let gen_cmds =
        match b.outcome with
        | Core_ir.Transitioned { commands; _ } -> commands
        | Core_ir.Rejected _ | Core_ir.Ignored _ -> []
      in
      if List.length spec_cmds <> List.length gen_cmds then
        Error
          (Structural_mismatch
             (Printf.sprintf "rule %s: spec emits %d commands, TS emits %d" r.id
                (List.length spec_cmds) (List.length gen_cmds)))
      else
        let rec check_pairs = function
          | [], [] -> Ok ()
          | sc :: scs, gc :: gcs ->
              let* () = check_command ec r sc gc in
              check_pairs (scs, gcs)
          | [], _ :: _ | _ :: _, [] ->
              invalid_arg
                "Equiv.check_rule_commands: command lists differ in length (checked above)"
        in
        check_pairs (spec_cmds, gen_cmds)

(* 3. Same emitted commands for each transitioned rule. Outcomes and rules are already proved
   identical, so each transitioned rule of the spec matches the corresponding generated branch. *)
let check_commands ec gen_branches =
  let rec check_rules = function
    | [] -> Ok ()
    | ((r : rule), _) :: rest -> (
        match r.kind with
        | EventDriven { outcome = Transition { commands = spec_cmds; _ }; _ } ->
            let* () = check_rule_commands ec gen_branches r spec_cmds in
            check_rules rest
        | EventDriven { outcome = Reject _ | Ignore _; _ }
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
            check_rules rest)
  in
  check_rules ec.spec_guards

let validate_event sym ts (spec : spec) (ev_case : Core_ir.event_case) =
  let ec = make_event_check sym ts spec ev_case.event in
  let* gen_branches = lift_branches ec ev_case.branches in
  let* () = check_outcomes ec gen_branches in
  let* () = check_next_states ec gen_branches in
  let* () = check_commands ec gen_branches in
  Ok (List.length ev_case.branches)

let validate_ir ?(imported_specs = []) (spec : spec) (ir : Core_ir.step_ir) =
  let spec = Ears.Elaborate.spec spec in
  let sym = Symbolic.create ~imported_specs spec in
  let ts = Ts.create sym in
  let spec_events = Ts.events ts in
  let gen_events = List.map (fun (c : Core_ir.event_case) -> c.event) ir.cases in
  let missing = List.filter (fun ev -> not (List.mem ev gen_events)) spec_events in
  let extra = List.filter (fun ev -> not (List.mem ev spec_events)) gen_events in
  if missing <> [] then
    Error
      (Structural_mismatch ("generated step() is missing event cases: " ^ String.concat ", " missing))
  else if extra <> [] then
    Error
      (Structural_mismatch
         ("generated step() has unexpected event cases: " ^ String.concat ", " extra))
  else
    let rec go branches_checked = function
      | [] -> Ok { events_checked = List.length ir.cases; branches_checked }
      | c :: rest ->
          Result.bind (validate_event sym ts spec c) (fun n -> go (branches_checked + n) rest)
    in
    go 0 ir.cases

let validate_ts ?(imported_specs = []) (spec : spec) (ts_source : string) =
  match Parse_ts.parse_step ts_source with
  | Error msg -> Error (Parse_error msg)
  | Ok ir -> validate_ir ~imported_specs spec ir

let validate_rust ?(imported_specs = []) (spec : spec) (rust_source : string) =
  match Parse_rust.parse_step rust_source with
  | Error msg -> Error (Parse_error msg)
  | Ok ir -> validate_ir ~imported_specs spec ir

let validate_ocaml ?(imported_specs = []) (spec : spec) (ocaml_source : string) =
  match Parse_ocaml.parse_step ocaml_source with
  | Error msg -> Error (Parse_error msg)
  | Ok ir -> validate_ir ~imported_specs spec ir
