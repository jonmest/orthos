open Ears.Ast
open Ears.System_ast
open System_rust_member

type binding =
  | Raw_expr of string * ty option
  | Member_ref of { state_expr : string; key_expr : string option; mod_name : string; sp : spec }

type context = {
  sys : Ears.System_ast.t;
  loaded : System.Load.t;
  ev_params : (string * param) list;
  helpers : Rust_operators.Helper.t list ref;
}

(* The member a name denotes (a component, or an element variable), the module of its core, and
   the spec it runs *)
type member = { state_expr : string; mod_name : string; sp : spec }

let comp_info ctx name =
  Option.map
    (fun (c : component) ->
      (c, member_mod ~sys:ctx.sys c.spec_alias, List.assoc c.spec_alias ctx.loaded.members))
    (find_component ctx.sys name)

let is_pop ctx name =
  match find_component ctx.sys name with
  | Some { kind = Many _; _ } -> true
  | Some { kind = One; _ } | None -> false

let field_is_string ctx env v f =
  match List.assoc_opt v env with
  | Some (Member_ref { sp; _ }) -> List.assoc_opt f sp.fields = Some TString
  | Some (Raw_expr _) | None -> (
      match comp_info ctx v with
      | Some (_, _, sp) -> List.assoc_opt f sp.fields = Some TString
      | None -> false)

let is_string_ref_expr ctx env = function
  | StringLit _ -> true
  | FieldAccess (Var v, f) -> field_is_string ctx env v f
  | FieldAccess
      ( ( IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
        | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ),
        _ )
  | IntLit _ | BoolLit _ | StateLit _ | QualState _ | EnumLit _ | Var _ | Quant _ | BinOp _ | Not _
  | In _ | Index _ | Call _ ->
      false

let is_owned_string_var ctx env = function
  | Var v -> (
      match List.assoc_opt v env with
      | Some (Raw_expr (_, ty)) -> ty = Some TString
      | Some (Member_ref _) -> false
      | None -> (
          match List.assoc_opt v ctx.ev_params with
          | Some p -> p.param_ty = TString && Option.is_none p.per
          | None -> false))
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      false

let expr_prec = function
  | BinOp ((Or | Implies), _, _) -> 0
  | BinOp (And, _, _) -> 1
  | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte), _, _) -> 2
  | BinOp ((Add | Sub), _, _) -> 3
  | BinOp ((Mul | Div | Mod), _, _) -> 4
  | Not _ -> 5
  | FieldAccess _ -> 0
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | In _ | Index _ | Call _ ->
      6

(* [scope] is the member whose predicate is being inlined, if any; [env] binds names to Rust. *)
let rec go ctx scope env = function
  | IntLit n -> string_of_int n
  | BoolLit true -> "true"
  | BoolLit false -> "false"
  | StringLit s -> Rust_syntax.string_lit s
  | StateLit s -> (
      match scope with
      | Some (mod_name, _) -> Printf.sprintf "%s::Status::%s" mod_name s
      | None -> Rust_syntax.string_lit s)
  | QualState (alias, s) -> Printf.sprintf "%s::Status::%s" (member_mod ~sys:ctx.sys alias) s
  | EnumLit (en, v) -> (
      match scope with
      | Some (mod_name, _) -> Printf.sprintf "%s::%s::%s" mod_name en v
      | None -> Printf.sprintf "%s::%s" en v)
  | Var v -> variable ctx scope env v
  | Not a -> Printf.sprintf "!%s" (operand ctx scope env 5 a)
  | In (k, Var pop) when is_pop ctx pop ->
      Printf.sprintf "world.%s.contains_key(%s)" pop (key_str_ref ctx scope env k)
  | In (k, coll) ->
      Printf.sprintf "%s.contains(&%s)" (operand ctx scope env 6 coll) (go ctx scope env k)
  | Index (Var pop, k) when is_pop ctx pop ->
      Printf.sprintf "world.%s[%s]" pop (key_str_ref ctx scope env k)
  | Index (Var p, k) when List.mem_assoc p ctx.ev_params ->
      Printf.sprintf "%s[%s]" p (key_str_ref ctx scope env k)
  | Index (m_e, k) ->
      Printf.sprintf "%s[%s]" (operand ctx scope env 6 m_e) (key_str_ref ctx scope env k)
  | FieldAccess (base, f) -> (
      match resolve_member ctx scope env base with
      | Some m -> read_member_field ~mod_name:m.mod_name ~sp:m.sp ~state_expr:m.state_expr f
      | None -> Printf.sprintf "%s.%s()" (operand ctx scope env 6 base) f)
  | BinOp (op, l, r) -> binop ctx scope env op l r
  | Quant (q, v, pop, body) -> quantifier ctx scope env q v pop body
  | Call (fn, args) -> call ctx scope env fn args

and variable ctx scope env v =
  match List.assoc_opt v env with
  | Some (Raw_expr (s, _)) -> s
  | Some (Member_ref { state_expr; _ }) -> state_expr
  | None -> (
      match scope with
      | Some (mod_name, sp) when List.mem v sp.states -> Printf.sprintf "%s::Status::%s" mod_name v
      | Some _ | None -> (
          match List.assoc_opt v ctx.ev_params with
          | Some _ -> v
          | None -> (
              match comp_info ctx v with
              | Some ({ kind = One; _ }, _, _) -> Printf.sprintf "(&world.%s)" v
              | Some ({ kind = Many _; _ }, _, _) -> Printf.sprintf "world.%s" v
              | None -> v)))

and binop ctx scope env op l r =
  match Rust_operators.shape op with
  | Implication -> go ctx scope env (BinOp (Or, Not l, r))
  | Checked_arithmetic h ->
      if not (List.mem h !(ctx.helpers)) then ctx.helpers := h :: !(ctx.helpers);
      Printf.sprintf "%s(%s, %s)" (Rust_operators.Helper.name h) (operand ctx scope env 0 l)
        (operand ctx scope env 0 r)
  | Infix (op_str, lp, rp) ->
      let compares_text = op = Eq || op = Neq in
      let side ~prec e other =
        if compares_text && is_owned_string_var ctx env e && is_string_ref_expr ctx env other then
          go ctx scope env e ^ ".as_str()"
        else operand ctx scope env prec e
      in
      Printf.sprintf "%s %s %s" (side ~prec:lp l r) op_str (side ~prec:rp r l)

and quantifier ctx scope env q v pop body =
  let meth = match q with All -> "all" | Any -> "any" in
  let _, mod_name, sp = Option.get (comp_info ctx pop) in
  if Ears.System_ast.uses_as_key v body then
    let key_v = v ^ "_key" in
    let element = Member_ref { state_expr = v; key_expr = Some key_v; mod_name; sp } in
    let body_rs = go ctx scope ((v, element) :: env) body in
    Printf.sprintf "world.%s.iter().%s(|(%s, %s)| %s)" pop meth key_v v body_rs
  else
    let element = Member_ref { state_expr = v; key_expr = None; mod_name; sp } in
    let body_rs = go ctx scope ((v, element) :: env) body in
    Printf.sprintf "world.%s.values().%s(|%s| %s)" pop meth v body_rs

(* A call is the application of a member's predicate (named [<member>.<predicate>]): its body is
   inlined over the member's state. Any other call is a plain function. *)
and call ctx scope env fn args =
  match method_of fn with
  | None -> Printf.sprintf "%s(%s)" fn (String.concat ", " (List.map (go ctx scope env) args))
  | Some pred_name -> (
      let unresolved () =
        invalid_arg
          ("System_rust_expr.call: " ^ pred_name
         ^ " is not a predicate of a member; the system checker resolves every method call")
      in
      match args with
      | [] -> unresolved ()
      | target_expr :: rest -> (
          match resolve_member ctx scope env target_expr with
          | None -> unresolved ()
          | Some m -> (
              match
                List.find_opt (fun (p : predicate) -> p.pred_name = pred_name) m.sp.predicates
              with
              | None -> unresolved ()
              | Some pred ->
                  let elaborated_body = Ears.Elaborate.expr m.sp pred.pred_body in
                  let p_bindings =
                    List.map2
                      (fun (pn, pty) a -> (pn, Raw_expr (go ctx scope env a, Some pty)))
                      pred.pred_params rest
                  in
                  let field_bindings =
                    List.map
                      (fun (fname, fty) ->
                        ( fname,
                          Raw_expr
                            ( read_member_field ~mod_name:m.mod_name ~sp:m.sp
                                ~state_expr:m.state_expr fname,
                              Some fty ) ))
                      m.sp.fields
                  in
                  go ctx (Some (m.mod_name, m.sp)) (p_bindings @ field_bindings) elaborated_body)))

and resolve_member ctx scope env = function
  | Var v -> (
      match List.assoc_opt v env with
      | Some (Member_ref { state_expr; mod_name; sp; _ }) -> Some { state_expr; mod_name; sp }
      | Some (Raw_expr _) -> None
      | None -> (
          match comp_info ctx v with
          | Some ({ kind = One; _ }, mod_name, sp) ->
              Some { state_expr = "world." ^ v; mod_name; sp }
          | Some ({ kind = Many _; _ }, _, _) | None -> None))
  | Index (Var pop, k) when is_pop ctx pop -> (
      match comp_info ctx pop with
      | Some (_, mod_name, sp) ->
          Some
            {
              state_expr = Printf.sprintf "world.%s[%s]" pop (key_str_ref ctx scope env k);
              mod_name;
              sp;
            }
      | None -> None)
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

(* The key variable an element of a population is bound with, if [k] is it *)
and bound_key env = function
  | Var v -> (
      match List.assoc_opt v env with
      | Some (Member_ref { key_expr; _ }) -> key_expr
      | Some (Raw_expr _) | None -> None)
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

(* A key as the borrowed [&str] a population indexes by *)
and key_str_ref ctx scope env k =
  match bound_key env k with
  | Some ke -> ke ^ ".as_str()"
  | None ->
      if is_string_ref_expr ctx env k then go ctx scope env k
      else if is_owned_string_var ctx env k then go ctx scope env k ^ ".as_str()"
      else Printf.sprintf "&%s" (operand ctx scope env 6 k)

and operand ctx scope env min_prec expr =
  let s = go ctx scope env expr in
  let p =
    match expr with
    | FieldAccess (base, f) -> (
        match resolve_member ctx scope env base with
        | Some m when is_payload_field m.sp f -> 0
        | Some _ | None -> 6)
    | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Var _ | Quant _
    | BinOp _ | Not _ | In _ | Index _ | Call _ ->
        expr_prec expr
  in
  if p < min_prec then "(" ^ s ^ ")" else s

let emit_expr ctx ~bound e = go ctx None bound e

let is_string_ref_like ctx ~bound = function
  | StringLit _ -> true
  | FieldAccess _ -> true
  | Var v -> (
      match List.assoc_opt v bound with
      | Some (Raw_expr (_, ty)) when ty = Some TString -> false
      | Some (Raw_expr _ | Member_ref _) | None -> not (List.mem_assoc v ctx.ev_params))
  | IntLit _ | BoolLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _ | Not _ | In _
  | Index _ | Call _ ->
      false
