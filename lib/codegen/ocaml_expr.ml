open Ears.Ast
open Model.Ir
open Ocaml_syntax
open Ocaml_payload

(* What a spec expression is printed against *)
type ctx = {
  prefix : string;
  param_var : string -> string;
  param_tys : (string * ty) list;
  model : model;
  params : string list;
}

let to_slot ~model ~param_tys ty e s =
  match Option.bind ty (fun ty -> Named.needs_wrap ~model ~param_tys ty e) with
  | Some n -> wrap_named n s
  | None -> s

(* The value [s] of expression [e] as its base, for an operator *)
let as_base ~model ~param_tys e s =
  match Named.of_expr ~model ~param_tys e with
  | Some n -> Printf.sprintf "(%s : %s.t :> %s)" s n.named_name (ocaml_ty (erase n.named_base))
  | None -> s

(* The enum an expression that is a map over every value of an enum is keyed by *)
let total_map_enum ~(model : model) = function
  | Var name -> (
      match List.assoc_opt name model.fields with
      | Some (TMap (TEnum e, _)) -> Some e
      | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _)
      | None ->
          None)
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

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

let is_map_field ~(model : model) = function
  | Var name -> (
      match List.assoc_opt name model.fields with
      | Some (TMap _) -> true
      | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _) | None ->
          false)
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      false

let variable ctx v =
  let { prefix; param_var; model; params; _ } = ctx in
  if v = model.state_field then status_of ~prefix ~model "state"
  else if List.mem v params then param_var v
  else if List.mem v model.states then prefix ^ v
  else if is_payload_field model v then payload_read ~prefix ~model ~state:"state" v
  else if List.mem_assoc v model.fields then "state." ^ prefix ^ v
  else if is_config model v then "config." ^ config_field v
  else invalid_arg ("Ocaml_expr: unresolved name " ^ v)

let rec expr ctx = function
  | IntLit n -> if n < 0 then Printf.sprintf "(%d)" n else string_of_int n
  | BoolLit true -> "true"
  | BoolLit false -> "false"
  | StringLit s -> Printf.sprintf "%S" s
  | StateLit s -> ctx.prefix ^ s
  | QualState (alias, s) -> Printf.sprintf "%s%s.%s" ctx.prefix (status_module alias) s
  | EnumLit (e, v) -> Printf.sprintf "%s%s.%s" ctx.prefix e v
  | Quant _ -> invalid_arg "Ocaml_expr: quantifier left after elaboration"
  | Var v -> variable ctx v
  | Not e -> Printf.sprintf "(not %s)" (expr ctx e)
  | In (elem, coll) ->
      let lookup = if is_map_field ~model:ctx.model coll then "List.mem_assoc" else "List.mem" in
      Printf.sprintf "(%s %s %s)" lookup (element_of ctx coll elem) (expr ctx coll)
  | Index (m_e, k_e) -> (
      match total_map_enum ~model:ctx.model m_e with
      | Some e -> Printf.sprintf "(%s%s.get %s %s)" ctx.prefix e (expr ctx m_e) (expr ctx k_e)
      | None -> Printf.sprintf "(List.assoc %s %s)" (element_of ctx m_e k_e) (expr ctx m_e))
  (* A sub-machine value is its status, the only field the type checker allows ([->status]) *)
  | FieldAccess (base, _) -> expr ctx base
  | Call (fn, args) -> call ctx fn args
  | BinOp (Eq, l, r) -> equality ctx ~negated:false l r
  | BinOp (Neq, l, r) -> equality ctx ~negated:true l r
  | BinOp (Implies, l, r) -> expr ctx (BinOp (Or, Not l, r))
  | BinOp (Lt, l, r) -> infix ctx "<" l r
  | BinOp (Lte, l, r) -> infix ctx "<=" l r
  | BinOp (Gt, l, r) -> infix ctx ">" l r
  | BinOp (Gte, l, r) -> infix ctx ">=" l r
  | BinOp (And, l, r) -> infix ctx "&&" l r
  | BinOp (Or, l, r) -> infix ctx "||" l r
  | BinOp (Add, l, r) -> infix ctx "+!" l r
  | BinOp (Sub, l, r) -> infix ctx "-!" l r
  | BinOp (Mul, l, r) -> infix ctx "*!" l r
  | BinOp (Div, l, r) -> infix ctx "/!" l r
  | BinOp (Mod, l, r) -> infix ctx "%!" l r

and call ctx fn args =
  match (fn, args) with
  | "set_status", [ m_e; k_e; st_e ] ->
      let ks = element_of ctx m_e k_e in
      Printf.sprintf "((%s, %s) :: List.remove_assoc %s %s)" ks (expr ctx st_e) ks (expr ctx m_e)
  | "add", [ s_e; elem_e ] ->
      let ss = expr ctx s_e and es = element_of ctx s_e elem_e in
      Printf.sprintf "(if List.mem %s %s then %s else %s :: %s)" es ss ss es ss
  | "remove", [ s_e; elem_e ] ->
      Printf.sprintf "(List.filter (fun __x -> __x <> %s) %s)" (element_of ctx s_e elem_e)
        (expr ctx s_e)
  | "put", [ m_e; k_e; v_e ] -> (
      match total_map_enum ~model:ctx.model m_e with
      | Some e ->
          Printf.sprintf "(%s%s.put %s %s %s)" ctx.prefix e (expr ctx m_e) (expr ctx k_e)
            (value_of ctx m_e v_e)
      | None ->
          let ks = element_of ctx m_e k_e in
          Printf.sprintf "((%s, %s) :: List.remove_assoc %s %s)" ks (value_of ctx m_e v_e) ks
            (expr ctx m_e))
  | fn, args -> (
      match find_fn ctx.model fn with
      | Some f ->
          Printf.sprintf "(checked_%s fns %s)" fn
            (String.concat " "
               (List.map2
                  (fun (x, _) a -> Printf.sprintf "~%s:(%s)" x (expr ctx a))
                  f.fn_params args))
      | None -> invalid_arg ("Ocaml_expr: unknown function " ^ fn))

(* Sets and partial maps are compared as unordered collections *)
and equality ctx ~negated l r =
  let { model; param_tys; _ } = ctx in
  let ls = operand ctx l and rs = operand ctx r in
  let ty =
    match expr_ty ~model ~param_tys l with Some _ as t -> t | None -> expr_ty ~model ~param_tys r
  in
  let comparison fn =
    Printf.sprintf (if negated then "(not (%s %s %s))" else "(%s %s %s)") fn ls rs
  in
  match ty with
  | Some (TSet _) -> comparison "set_eq"
  | Some (TMap _ as t) when not (is_total_map t) -> comparison "map_eq"
  | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TMap _) | None ->
      Printf.sprintf "(%s %s %s)" ls (if negated then "<>" else "=") rs

and infix ctx symbol l r = Printf.sprintf "(%s %s %s)" (operand ctx l) symbol (operand ctx r)

(* An operand of a comparison or arithmetic: a value of a named type is read as its base, so that it
   compares with literals and plain values *)
and operand ctx e = as_base ~model:ctx.model ~param_tys:ctx.param_tys e (expr ctx e)

(* An element of a Set, or key of a Map, as the collection holds it *)
and element_of ctx coll e =
  to_slot ~model:ctx.model ~param_tys:ctx.param_tys
    (Named.element_ty ~model:ctx.model ~param_tys:ctx.param_tys coll)
    e (expr ctx e)

(* A value of a Map, as the map holds it *)
and value_of ctx m e =
  to_slot ~model:ctx.model ~param_tys:ctx.param_tys
    (Named.value_ty ~model:ctx.model ~param_tys:ctx.param_tys m)
    e (expr ctx e)

let emit_expr_with ~prefix ~param_var ?(param_tys = []) ~model ~params e =
  expr { prefix; param_var; param_tys; model; params } e

let emit_expr ~model ?(param_tys = []) ~params e =
  emit_expr_with ~prefix:"" ~param_var:(fun v -> v) ~param_tys ~model ~params e
