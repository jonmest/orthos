open Ears.Ast
open Model.Ir
open Ts_syntax
open Ts_names

(* What a spec expression is evaluated in: [params] are read as
   [param_var name], and have the types [param_tys]. [status] is the
   expression that reads the status when it is not [state.tag]. *)
type context = {
  model : model;
  mode : mode;
  status : string option;
  param_var : string -> string;
  param_tys : (string * ty) list;
  params : string list;
}

(* The declared type of a field the expression names *)
let field_ty (model : model) e = Option.bind (var_name e) (fun v -> List.assoc_opt v model.fields)

(* A map keyed by Int is a record keyed by the key's decimal string *)
let is_int_keyed_map model e =
  match field_ty model e with
  | Some (TMap (k, _)) -> erase k = TInt
  | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _) | None -> false

(* A map that may lack keys, which is tested for them *)
let is_partial_map model e =
  match field_ty model e with
  | Some (TMap _ as t) -> not (is_total_map t)
  | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _) | None -> false

(* Wrap a key expression in String(...) when [m_e] is an Int-keyed map. *)
let map_key ~model m_e key_str =
  if is_int_keyed_map model m_e then Printf.sprintf "String(%s)" key_str else key_str

(* A value of a named type, from a value of its base: checked for a range
   type, which lint's [range-violation] check proves never fails *)
let wrap_named (n : named) value =
  match n.named_range with
  | Some _ -> Printf.sprintf "unwrapChecked(%s.of(%s))" n.named_name value
  | None -> Printf.sprintf "%s.of(%s).value" n.named_name value

(* The value [s] of expression [e], written to a slot of type [ty] *)
let to_slot ~model ~param_tys ty e s =
  match Option.bind ty (fun ty -> Named.needs_wrap ~model ~param_tys ty e) with
  | Some n -> wrap_named n s
  | None -> s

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

let is_collection_ty = function
  | Some (TSet _ | TMap _) -> true
  | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _) | None -> false

let is_status (model : model) e = var_name e = Some model.state_field

let name ctx v =
  let model = ctx.model in
  if v = model.state_field then Option.value ctx.status ~default:"state.tag"
  else if List.mem v ctx.params then ctx.param_var v
  else if List.mem v model.states then Printf.sprintf "%S" v
  else if List.mem_assoc v model.fields then "state." ^ ts_field ~mode:ctx.mode v
  else if is_config model v then "config." ^ ts_field ~mode:ctx.mode v
  else invalid_arg ("Ts.emit_expr: unresolved name " ^ v)

(* [isState(state, "S")] for a test that pins the status to the state [s] *)
let pinned_state (model : model) f s =
  if f = model.state_field && List.mem s model.states then
    Some (Printf.sprintf "isState(state, %s)" (string_lit s))
  else None

let rec emit ctx = function
  | IntLit n -> int_lit ~mode:ctx.mode n
  | BoolLit b -> string_of_bool b
  | StringLit s | StateLit s | QualState (_, s) | EnumLit (_, s) -> string_lit s
  | Quant _ -> invalid_arg "Ts.emit_expr: quantifier left after elaboration"
  | Var v -> name ctx v
  | Not e -> Printf.sprintf "!%s" (operand ctx 5 e)
  | In (elem, coll) -> membership ctx elem coll
  | Index (m_e, k_e) -> Printf.sprintf "%s[%s]" (emit ctx m_e) (key_of ctx m_e k_e)
  (* A sub-machine value is its status, the only field the type checker
     allows ([->status]) *)
  | FieldAccess (base, _) -> emit ctx base
  | Call (fn, args) -> call ctx fn args
  | BinOp (op, l, r) -> binary ctx op l r

(* An element of a Set, or a key of a Map, as the collection holds it *)
and key_of ctx coll k =
  map_key ~model:ctx.model coll
    (slot ctx (Named.element_ty ~model:ctx.model ~param_tys:ctx.param_tys coll) k)

(* The expression [e], written to a slot of type [ty] *)
and slot ctx ty e = to_slot ~model:ctx.model ~param_tys:ctx.param_tys ty e (emit ctx e)

and operand ctx min_prec e =
  let s = emit ctx e in
  if Ts_operators.precedence e < min_prec then "(" ^ s ^ ")" else s

and membership ctx elem coll =
  let es = slot ctx (Named.element_ty ~model:ctx.model ~param_tys:ctx.param_tys coll) elem in
  let cs = emit ctx coll in
  if is_partial_map ctx.model coll then
    Printf.sprintf "Object.prototype.hasOwnProperty.call(%s, %s)" cs
      (map_key ~model:ctx.model coll es)
  else Printf.sprintf "%s.includes(%s)" cs es

and call ctx fn args =
  match (fn, args) with
  | "set_status", [ m_e; k_e; st_e ] ->
      Printf.sprintf "{ ...%s, [%s]: %s }" (emit ctx m_e) (key_of ctx m_e k_e) (emit ctx st_e)
  | "add", [ s_e; elem_e ] ->
      let ss = emit ctx s_e and es = key_of ctx s_e elem_e in
      Printf.sprintf "(%s.includes(%s) ? %s : [...%s, %s])" ss es ss ss es
  | "remove", [ s_e; elem_e ] ->
      Printf.sprintf "%s.filter((item) => item !== %s)" (emit ctx s_e) (emit ctx elem_e)
  | "put", [ m_e; k_e; v_e ] ->
      let vs = slot ctx (Named.value_ty ~model:ctx.model ~param_tys:ctx.param_tys m_e) v_e in
      Printf.sprintf "{ ...%s, [%s]: %s }" (emit ctx m_e) (key_of ctx m_e k_e) vs
  | _ -> (
      match find_fn ctx.model fn with
      | Some f ->
          Printf.sprintf "%s(fns%s)" (checked_name f)
            (String.concat "" (List.map (fun a -> ", " ^ emit ctx a) args))
      | None -> invalid_arg ("Ts.emit_expr: unknown function " ^ fn))

and binary ctx op l r =
  let model = ctx.model in
  let compares_collections =
    is_collection_ty (expr_ty ~model ~param_tys:ctx.param_tys l)
    || is_collection_ty (expr_ty ~model ~param_tys:ctx.param_tys r)
  in
  match op with
  | (Eq | Neq) when compares_collections ->
      let equal = Printf.sprintf "deepEqual(%s, %s)" (emit ctx l) (emit ctx r) in
      if op = Eq then equal else "!" ^ equal
  | (Eq | Neq) when is_status model l || is_status model r -> status_test ctx op l r
  | Div | Mod ->
      let fn = Option.get (Ts_operators.euclidean op) in
      Printf.sprintf "%s(%s, %s)" fn (emit ctx l) (emit ctx r)
  | Implies -> emit ctx (BinOp (Or, Not l, r))
  | And when has_payloads model && payload_reads model r <> [] -> narrowed_and ctx l r
  | Or | And | Eq | Neq | Lt | Lte | Gt | Gte | Add | Sub | Mul -> (
      match Ts_operators.infix op with
      | Some (symbol, lp, rp) ->
          Printf.sprintf "%s %s %s" (operand ctx lp l) symbol (operand ctx rp r)
      | None -> invalid_arg "Ts.emit_expr: Implies, Div and Mod are not infix")

(* A test of the status reads it through a [string], so that it never
   narrows [state]: a guard may test the status again after an earlier
   test or an earlier rule's return has narrowed it, which TypeScript
   rejects as a comparison without overlap. Narrowing for payload reads
   is explicit (see [step]). *)
and status_test ctx op l r =
  let side e =
    if is_status ctx.model e then Option.value ctx.status ~default:"(state.tag as string)"
    else operand ctx 3 e
  in
  Printf.sprintf "%s %s %s" (side l) (if op = Eq then "===" else "!==") (side r)

(* Narrow `state` to the state pinned in [l] so TypeScript accepts payload
   field reads in [r], including inside negated `otherwise` guards like
   `!(isState(state, "Open") && state.assignee !== "")`. *)
and narrowed_and ctx l r =
  let ls = match narrow_pin ctx l with Some s -> s | None -> operand ctx 1 l in
  Printf.sprintf "%s && %s" ls (operand ctx 2 r)

and narrow_pin ctx = function
  | (BinOp (Eq, Var f, StateLit s) | BinOp (Eq, StateLit s, Var f))
    when Option.is_some (pinned_state ctx.model f s) ->
      pinned_state ctx.model f s
  | BinOp (Eq, Var f, Var s) when Option.is_some (pinned_state ctx.model f s) ->
      pinned_state ctx.model f s
  | BinOp (Eq, Var s, Var f) when Option.is_some (pinned_state ctx.model f s) ->
      pinned_state ctx.model f s
  | BinOp (And, a, b) -> (
      match narrow_pin ctx a with
      | Some na -> Some (Printf.sprintf "%s && %s" na (operand ctx 2 b))
      | None ->
          Option.map (fun nb -> Printf.sprintf "%s && %s" (operand ctx 1 a) nb) (narrow_pin ctx b))
  | BinOp _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Var _
  | Quant _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

let emit_expr_with ~mode ?status ~param_var ?(param_tys = []) ~model ~params e =
  emit { model; mode; status; param_var; param_tys; params } e

let emit_expr_typed ~mode ?status ~model ~param_tys ~params e =
  emit_expr_with ~mode ?status
    ~param_var:(fun v -> "event." ^ ts_field ~mode v)
    ~param_tys ~model ~params e

let emit_expr ~mode ~model ~params e = emit_expr_typed ~mode ~model ~param_tys:[] ~params e
