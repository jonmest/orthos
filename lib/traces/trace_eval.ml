open Ears.Ast
open Trace_types
open Trace_itf

(* The type checker resolves every name and checks every operand, and trace
   values are decoded at their declared types: reaching this is a bug *)
let ill_typed what e =
  invalid_arg
    (Printf.sprintf "Trace.eval: %s in `%s` (ruled out by the type checker)" what (string_of_expr e))

let rec eval_expr ?calls ~(states : string list) ~(env : (string * value) list) e :
    (value, eval_error) result =
  let eval = eval_expr ?calls ~states ~env in
  match e with
  | IntLit n -> Ok (VInt n)
  | BoolLit b -> Ok (VBool b)
  | StringLit s -> Ok (VString s)
  | StateLit s | QualState (_, s) -> Ok (VState s)
  | EnumLit (_, v) -> Ok (VEnum v)
  | Quant _ -> ill_typed "quantifier left after elaboration" e
  | Var v -> (
      match List.assoc_opt v env with
      | Some vl -> Ok vl
      | None -> if List.mem v states then Ok (VState v) else ill_typed "unbound name" e)
  | Not a ->
      let* b = eval_bool ?calls ~states ~env a in
      Ok (VBool (not b))
  | In (elem_e, coll_e) -> (
      let* ev = eval elem_e in
      let* coll = eval coll_e in
      match coll with
      | VSet xs -> Ok (VBool (List.mem ev xs))
      | VMap kvs -> Ok (VBool (List.mem_assoc ev kvs))
      | VInt _ | VBool _ | VString _ | VState _ | VEnum _ -> ill_typed "Set or Map expected" coll_e)
  | Index (m_e, k_e) -> (
      let* key = eval k_e in
      let* kvs = eval_map ?calls ~states ~env m_e in
      match List.assoc_opt key kvs with
      | Some v -> Ok v
      | None -> Error (MissingKey { expr = e; key }))
  | FieldAccess (base, "status") -> eval base
  | FieldAccess _ -> ill_typed "unsupported field access" e
  | Call (fn, args) -> eval_call ?calls ~states ~env e fn args
  | BinOp (op, l, r) -> eval_binop ?calls ~states ~env e op l r

and eval_bool ?calls ~states ~env e =
  let* v = eval_expr ?calls ~states ~env e in
  match v with
  | VBool b -> Ok b
  | VInt _ | VString _ | VState _ | VEnum _ | VSet _ | VMap _ -> ill_typed "Bool expected" e

and eval_int ?calls ~states ~env e =
  let* v = eval_expr ?calls ~states ~env e in
  match v with
  | VInt n -> Ok n
  | VBool _ | VString _ | VState _ | VEnum _ | VSet _ | VMap _ -> ill_typed "Int expected" e

and eval_set ?calls ~states ~env e =
  let* v = eval_expr ?calls ~states ~env e in
  match v with
  | VSet xs -> Ok xs
  | VInt _ | VBool _ | VString _ | VState _ | VEnum _ | VMap _ -> ill_typed "Set expected" e

and eval_map ?calls ~states ~env e =
  let* v = eval_expr ?calls ~states ~env e in
  match v with
  | VMap kvs -> Ok kvs
  | VInt _ | VBool _ | VString _ | VState _ | VEnum _ | VSet _ -> ill_typed "Map expected" e

and eval_call ?calls ~states ~env e fn args =
  let eval = eval_expr ?calls ~states ~env in
  match (fn, args) with
  | "add", [ s_e; elem_e ] ->
      let* ev = eval elem_e in
      let* xs = eval_set ?calls ~states ~env s_e in
      Ok (VSet (if List.mem ev xs then xs else xs @ [ ev ]))
  | "remove", [ s_e; elem_e ] ->
      let* ev = eval elem_e in
      let* xs = eval_set ?calls ~states ~env s_e in
      Ok (VSet (List.filter (fun x -> x <> ev) xs))
  | ("put" | "set_status"), [ m_e; k_e; v_e ] ->
      let* kv = eval k_e in
      let* vv = eval v_e in
      let* kvs = eval_map ?calls ~states ~env m_e in
      Ok (VMap ((kv, vv) :: List.remove_assoc kv kvs))
  | _ when Option.fold ~none:false ~some:(fun c -> List.mem fn c.declared) calls -> (
      (* A pure function returns what the trace recorded it returned *)
      let* args = map_results_s eval args in
      let made = Option.fold ~none:[] ~some:(fun c -> c.made) calls in
      let recorded c =
        c.fn = fn && List.length c.args = List.length args && List.for_all2 equal_value c.args args
      in
      match List.find_opt recorded made with
      | Some c -> Ok c.result
      | None -> Error (MissingCall { expr = e; args }))
  | _ -> ill_typed "unknown function" e

and eval_binop ?calls ~states ~env e op l r =
  let eval = eval_expr ?calls ~states ~env in
  let bool_of = eval_bool ?calls ~states ~env in
  let int_of = eval_int ?calls ~states ~env in
  (* Spec Int is unbounded; replay must never wrap silently *)
  let checked_int arith ~overflows =
    let* a = int_of l in
    let* b = int_of r in
    let n = arith a b in
    if overflows a b n then Error (IntOverflow { expr = e; left = a; right = b }) else Ok (VInt n)
  in
  let compare_ints cmp =
    let* a = int_of l in
    let* b = int_of r in
    Ok (VBool (cmp a b))
  in
  let divide result =
    let* a = int_of l in
    let* b = int_of r in
    if b = 0 then Error (IntOverflow { expr = e; left = a; right = b }) else Ok (VInt (result a b))
  in
  match op with
  (* [and]/[or] short-circuit like the generated cores, so a guard such as
     [k in m and m[k] > 0] never reads a missing key *)
  | And ->
      let* a = bool_of l in
      if a then bool_of r |> Result.map (fun b -> VBool b) else Ok (VBool false)
  | Or ->
      let* a = bool_of l in
      if a then Ok (VBool true) else bool_of r |> Result.map (fun b -> VBool b)
  | Implies ->
      let* a = bool_of l in
      if a then bool_of r |> Result.map (fun b -> VBool b) else Ok (VBool true)
  | Eq ->
      let* a = eval l in
      let* b = eval r in
      Ok (VBool (equal_value a b))
  | Neq ->
      let* a = eval l in
      let* b = eval r in
      Ok (VBool (not (equal_value a b)))
  | Lt -> compare_ints ( < )
  | Lte -> compare_ints ( <= )
  | Gt -> compare_ints ( > )
  | Gte -> compare_ints ( >= )
  (* Overflow flips the result's sign away from the operands' *)
  | Add -> checked_int ( + ) ~overflows:(fun a b n -> a >= 0 = (b >= 0) && n >= 0 <> (a >= 0))
  | Sub -> checked_int ( - ) ~overflows:(fun a b n -> a >= 0 <> (b >= 0) && n >= 0 <> (a >= 0))
  | Mul ->
      checked_int ( * ) ~overflows:(fun a b n -> a <> 0 && (n / a <> b || (a = -1 && b = min_int)))
  | Div ->
      divide (fun a b ->
          let q = a / b and rem = a mod b in
          if rem < 0 then if b > 0 then q - 1 else q + 1 else q)
  | Mod ->
      divide (fun a b ->
          let rem = a mod b in
          if rem < 0 then rem + abs b else rem)

(* [Ok true] when [check] holds for every item, stopping at the first item
   that fails or cannot be evaluated *)
let rec for_all_ok check = function
  | [] -> Ok true
  | x :: xs -> (
      match check x with Ok true -> for_all_ok check xs | (Ok false | Error _) as r -> r)

let mentions_any_var vars e =
  exists_expr (fun x -> match var_name x with Some v -> List.mem v vars | None -> false) e

let rec split_conjuncts e =
  match e with
  | BinOp (And, l, r) -> split_conjuncts l @ split_conjuncts r
  | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte | Or | Implies | Add | Sub | Mul | Div | Mod), _, _)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      [ e ]

let same_set a b =
  let sa = List.sort_uniq String.compare a in
  let sb = List.sort_uniq String.compare b in
  sa = sb

let get_state_name ~state_field st =
  match List.assoc_opt state_field st.fields with
  | Some (VState s) -> s
  | Some (VInt _ | VBool _ | VString _ | VEnum _ | VSet _ | VMap _) | None -> ""
