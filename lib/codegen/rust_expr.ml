open Ears.Ast
open Model.Ir
open Rust_syntax
open Rust_payload

(* A value of a named type, from a value of its base: checked for a range
   type, which lint's [range-violation] check proves never fails *)
let wrap_named (n : named) value =
  match n.named_range with
  | Some _ ->
      Printf.sprintf
        "%s::try_from(%s).expect(\"in range: the spec's lint reports range-violation\")"
        n.named_name value
  | None -> Printf.sprintf "%s::from(%s)" n.named_name value

(* The value [s] of expression [e], written to a slot of type [ty] *)
let to_slot ~model ~param_tys ty e s =
  match Option.bind ty (fun ty -> Named.needs_wrap ~model ~param_tys ty e) with
  | Some n -> wrap_named n s
  | None -> s

(* The value [s] of expression [e] as its base, for an operator *)
let as_base ~model ~param_tys e s =
  match Named.of_expr ~model ~param_tys e with
  | Some n -> (
      match erase n.named_base with
      | TString -> s ^ ".as_str()"
      | TInt | TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> s ^ ".get()")
  | None -> s

let is_total_map_expr ~(model : model) = function
  | Var name -> (
      match List.assoc_opt name model.fields with Some t -> is_total_map t | None -> false)
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      false

(* A field holding a Map: membership in it is membership of a key *)
let is_map_field ~(model : model) = function
  | Var name -> (
      match List.assoc_opt name model.fields with
      | Some (TMap _) -> true
      | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _) | None ->
          false)
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      false

let rec expr_ty ~(model : model) ~(param_tys : (string * ty) list) = function
  | Var v -> (
      match List.assoc_opt v param_tys with
      | Some t -> Some t
      | None -> List.assoc_opt v model.fields)
  | Call (("add" | "remove" | "put" | "set_status"), coll :: _) -> expr_ty ~model ~param_tys coll
  | Index (m, _) -> (
      match expr_ty ~model ~param_tys m with
      | Some (TMap (_, vt)) -> Some vt
      | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _) | None ->
          None)
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | FieldAccess _ | Call _ ->
      None

let is_set_ty = function
  | Some (TSet _) -> true
  | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TMap _) | None -> false

let expr_prec ~(model : model) ~(params : string list) = function
  | BinOp ((Or | Implies), _, _) -> 0
  | BinOp (And, _, _) -> 1
  | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte), _, _) -> 2
  | Not _ -> 5
  | Var v when (not (List.mem v params)) && is_payload_field model v -> 0
  | BinOp ((Add | Sub | Mul | Div | Mod), _, _)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | In _ | Index _ | FieldAccess _ | Call _ ->
      6

type context = {
  prefix : string;
  param_var : string -> string;
  param_tys : (string * ty) list;
  model : model;
  params : string list;
}

let local_name ctx ?(also = []) base = clean_rust_local ~reserved:(also @ ctx.params) base

(* A string literal is a [&str] in Rust. Where an owned [String] is needed (collection membership,
   keys and elements), emit it as one. *)
let rec owned ctx = function
  | StringLit s -> Printf.sprintf "String::from(%s)" (string_lit s)
  | ( IntLit _ | BoolLit _ | StateLit _ | QualState _ | EnumLit _ | Var _ | Quant _ | BinOp _
    | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
      expr ctx e

and expr ctx = function
  | IntLit n -> string_of_int n
  | BoolLit true -> "true"
  | BoolLit false -> "false"
  | StringLit s -> string_lit s
  | StateLit s -> Printf.sprintf "%sStatus::%s" ctx.prefix s
  | QualState (alias, s) -> Printf.sprintf "%s%s::%s" ctx.prefix (status_enum alias) s
  | EnumLit (e, v) -> Printf.sprintf "%s%s::%s" ctx.prefix e v
  | Quant _ -> invalid_arg "Rust.emit_expr: quantifier left after elaboration"
  | Var v -> variable ctx v
  | Not e -> "!" ^ operand_at ctx 5 e
  | In (elem, coll) ->
      let es = element_of ctx coll elem and cs = operand_at ctx 6 coll in
      if is_map_field ~model:ctx.model coll then Printf.sprintf "%s.contains_key(&%s)" cs es
      else Printf.sprintf "%s.contains(&%s)" cs es
  | Index (m_e, k_e) when is_total_map_expr ~model:ctx.model m_e ->
      Printf.sprintf "%s[%s]" (operand_at ctx 6 m_e) (expr ctx k_e)
  | Index (m_e, k_e) -> Printf.sprintf "%s[&%s]" (operand_at ctx 6 m_e) (element_of ctx m_e k_e)
  (* A sub-machine value is its status, the only field the type checker allows ([->status]) *)
  | FieldAccess (base, _) -> expr ctx base
  | Call (fn, args) -> call ctx fn args
  | BinOp (op, l, r) -> binop ctx op l r

and variable ctx v =
  let model = ctx.model in
  if v = model.state_field then status_of ~model "state"
  else if List.mem v ctx.params then ctx.param_var v
  else if List.mem v model.states then Printf.sprintf "%sStatus::%s" ctx.prefix v
  else if is_payload_field model v then payload_read ~prefix:ctx.prefix ~model ~state:"state" v
  else if List.mem_assoc v model.fields then "state." ^ v
  else if is_config model v then "config." ^ Names.rust_ident v
  else invalid_arg ("Rust.emit_expr: unresolved name " ^ v)

(* The collection operations return a copy with the change, and the pure functions go through
   [fns] *)
and call ctx fn args =
  match (fn, args) with
  | "set_status", [ m_e; k_e; st_e ] ->
      let m = local_name ctx "map" in
      Printf.sprintf "{ let mut %s = %s.clone(); %s.insert(%s.clone(), %s); %s }" m
        (operand_at ctx 6 m_e) m (element_of ctx m_e k_e) (expr ctx st_e) m
  | "add", [ s_e; elem_e ] ->
      let s = local_name ctx "set" in
      let v = local_name ctx ~also:[ s ] "elem" in
      Printf.sprintf
        "{ let mut %s = %s.clone(); let %s = %s.clone(); if !%s.contains(&%s) { %s.push(%s); } %s }"
        s (operand_at ctx 6 s_e) v (element_of ctx s_e elem_e) s v s v s
  | "remove", [ s_e; elem_e ] ->
      let s = local_name ctx "set" in
      let x = local_name ctx ~also:[ s ] "item" in
      let es =
        to_slot ~model:ctx.model ~param_tys:ctx.param_tys
          (Named.element_ty ~model:ctx.model ~param_tys:ctx.param_tys s_e)
          elem_e (expr ctx elem_e)
      in
      Printf.sprintf "{ let mut %s = %s.clone(); %s.retain(|%s| *%s != %s); %s }" s
        (operand_at ctx 6 s_e) s x x es s
  | "put", [ m_e; k_e; v_e ] when is_total_map_expr ~model:ctx.model m_e ->
      Printf.sprintf "%s.put(%s, %s.clone())" (operand_at ctx 6 m_e) (expr ctx k_e)
        (value_of ctx m_e v_e)
  | "put", [ m_e; k_e; v_e ] ->
      let m = local_name ctx "map" in
      Printf.sprintf "{ let mut %s = %s.clone(); %s.insert(%s.clone(), %s.clone()); %s }" m
        (operand_at ctx 6 m_e) m (element_of ctx m_e k_e) (value_of ctx m_e v_e) m
  | _, _ when Option.is_some (find_fn ctx.model fn) ->
      Printf.sprintf "fns.%s(%s)" fn (String.concat ", " (List.map (expr ctx) args))
  | _, _ -> invalid_arg ("Rust.emit_expr: unknown function " ^ fn)

and binop ctx op l r =
  match Rust_operators.shape op with
  | Checked_arithmetic h ->
      Printf.sprintf "%s(%s, %s)" (Rust_operators.Helper.name h) (operand ctx 0 l) (operand ctx 0 r)
  | Implication -> expr ctx (BinOp (Or, Not l, r))
  | Infix _
    when (op = Eq || op = Neq)
         && (is_set_ty (expr_ty ~model:ctx.model ~param_tys:ctx.param_tys l)
            || is_set_ty (expr_ty ~model:ctx.model ~param_tys:ctx.param_tys r)) ->
      let ls = expr ctx l and rs = expr ctx r in
      if op = Eq then Printf.sprintf "set_eq(&%s, &%s)" ls rs
      else Printf.sprintf "!set_eq(&%s, &%s)" ls rs
  | Infix (op_str, lp, rp) -> Printf.sprintf "%s %s %s" (operand ctx lp l) op_str (operand ctx rp r)

and operand_at ctx min_prec e =
  let s = expr ctx e in
  if expr_prec ~model:ctx.model ~params:ctx.params e < min_prec then "(" ^ s ^ ")" else s

(* An operand of a comparison or arithmetic: a value of a named type is read as its base, so that
   it compares with literals and plain values *)
and operand ctx min_prec e =
  match Named.of_expr ~model:ctx.model ~param_tys:ctx.param_tys e with
  | Some _ -> as_base ~model:ctx.model ~param_tys:ctx.param_tys e (operand_at ctx 6 e)
  | None -> operand_at ctx min_prec e

(* An owned element of a Set, or key of a Map, as the collection holds it *)
and element_of ctx coll e =
  to_slot ~model:ctx.model ~param_tys:ctx.param_tys
    (Named.element_ty ~model:ctx.model ~param_tys:ctx.param_tys coll)
    e (owned ctx e)

(* An owned value of a Map, as the map holds it *)
and value_of ctx m e =
  to_slot ~model:ctx.model ~param_tys:ctx.param_tys
    (Named.value_ty ~model:ctx.model ~param_tys:ctx.param_tys m)
    e (owned ctx e)

let emit_expr_with ~prefix ~param_var ?(param_tys = []) ~model ~params e =
  expr { prefix; param_var; param_tys; model; params } e

let emit_expr ~model ?(param_tys = []) ~params e =
  emit_expr_with ~prefix:"" ~param_var:(fun v -> v) ~param_tys ~model ~params e

(* A value of the type is owned: reading it from a borrow clones it *)
let rec is_owned = function
  | TString | TSet _ | TMap _ -> true
  | TNamed n -> is_owned n.named_base
  | TInt | TBool | TState _ | TRef _ | TEnum _ -> false

let owned_value_with ~prefix ~param_var ~(model : model) ~params ?(param_tys = []) ty e =
  let owned t = match t with Some t -> is_owned t | None -> false in
  let value =
    match (ty, e) with
    | Some TString, StringLit s -> Printf.sprintf "String::from(%s)" (string_lit s)
    | t, Var v when owned t && List.mem v params -> param_var v ^ ".clone()"
    | t, Var v when owned t && List.mem_assoc v model.fields && not (is_payload_field model v) ->
        "state." ^ v ^ ".clone()"
    | t, Var v when owned t && is_config model v -> "config." ^ Names.rust_ident v ^ ".clone()"
    | t, Index _ when owned t ->
        emit_expr_with ~prefix ~param_var ~param_tys ~model ~params e ^ ".clone()"
    | ( ( Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _)
        | None ),
        ( IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Var _
        | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) ) ->
        emit_expr_with ~prefix ~param_var ~param_tys ~model ~params e
  in
  to_slot ~model ~param_tys ty e value
