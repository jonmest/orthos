open Ears.Ast
open Ears.System_ast
open Ts_syntax

(* The TypeScript type of a spec type in a system's world: every name is a
   string, and a map is keyed by strings *)
let rec ts_ty ~mode = function
  | TInt -> ( match mode.numbers with Number -> "number" | Bigint -> "bigint")
  | TBool -> "boolean"
  | TString -> "string"
  | TState _ | TRef _ | TEnum _ -> "string"
  | TNamed n -> ts_ty ~mode n.named_base
  | TSet t -> Printf.sprintf "readonly %s[]" (ts_ty ~mode t)
  | TMap (_, v) -> Printf.sprintf "Readonly<Record<string, %s>>" (ts_ty ~mode v)

(* The property of a member's state a system expression reads: the status is [tag] *)
let ts_state_field ~mode name = if name = state_field then "tag" else ts_field ~mode name

(* The value a created member starts with for a field its creation does
   not give ({!Ears.Ast.creation_default}) *)
let default_value ~mode (sp : spec) fname (ty : ty) =
  match creation_default sp fname ty with
  | Some (IntLit n) -> int_lit ~mode n
  | Some (BoolLit b) -> string_of_bool b
  | Some (StringLit s | StateLit s | EnumLit (_, s)) -> string_lit s
  | Some (BinOp _ | Var _ | QualState _ | Quant _ | Not _ | In _ | Index _ | FieldAccess _ | Call _)
    ->
      invalid_arg "System_ts_expr.default_value: creation_default returns a literal"
  | None -> (
      match ty with
      | TMap _ -> "{}"
      | TSet _ -> "[]"
      | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ ->
          invalid_arg "System_ts_expr.default_value: every scalar type has a creation default")

let key_expr ~emit = function
  | StringLit s -> string_lit s
  | ( IntLit _ | BoolLit _ | StateLit _ | QualState _ | EnumLit _ | Var _ | Quant _ | BinOp _
    | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
      Printf.sprintf "String(%s)" (emit e)

(* The expression an event or a member predicate is evaluated in *)
type context = {
  sys : Ears.System_ast.t;
  loaded : System.Load.t;
  mode : mode;
  ev_params : (string * ty) list;
  members : (string * string) list;  (** the variables bound to a member, with its population *)
  member_keys : (string * string) list;
      (** the variables bound to a member whose key is known, with the expression of the key *)
}

let is_pop ctx name =
  match find_component ctx.sys name with
  | Some { kind = Many _; _ } -> true
  | Some { kind = One; _ } | None -> false

(* A key of a population, as the record that holds it is indexed: a member stands for its key,
   which is the record's key already *)
let member_key ctx = function
  | Var v -> Option.map (fun key -> (v, key)) (List.assoc_opt v ctx.member_keys)
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

let key_js ctx sub k =
  match member_key ctx k with
  | Some (_, key) -> key
  | None ->
      let is_string =
        match k with
        | StringLit _ -> true
        | Var v -> List.assoc_opt v ctx.ev_params = Some TString
        | IntLit _ | BoolLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _ | Not _
        | In _ | Index _ | FieldAccess _ | Call _ ->
            false
      in
      if is_string then sub k else Printf.sprintf "String(%s)" (sub k)

(* The spec of the member [target] names: a variable bound to a member of a
   population, a singleton, or a population indexed by key *)
let member_of ctx target =
  let spec_of name =
    Option.map
      (fun (c : component) -> (c, List.assoc c.spec_alias ctx.loaded.members))
      (find_component ctx.sys name)
  in
  match target with
  | Var v -> (
      match List.assoc_opt v ctx.members with Some pop -> spec_of pop | None -> spec_of v)
  | Index (Var pop, _) when is_pop ctx pop -> spec_of pop
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

(* A member's own state names in its predicate's body, as the strings its
   [tag] holds *)
let states_as_literals (sp : spec) ~bound =
  map_expr (function
    | Var s when List.mem s sp.states && not (List.mem_assoc s bound) -> StateLit s
    | e -> e)

(* A call of the method [pred_name] of a member's predicate on [target]:
   the predicate's body, over the arguments and the member's fields *)
let rec predicate_call ctx env ~pred_name args =
  let unresolved () =
    invalid_arg
      ("System_ts_expr.predicate_call: " ^ pred_name
     ^ " is not a predicate of a member; the system checker resolves every method call")
  in
  match args with
  | [] -> unresolved ()
  | target :: rest -> (
      let target_js = emit ctx env target in
      match member_of ctx target with
      | None -> unresolved ()
      | Some (_, sp) -> (
          match List.find_opt (fun (p : predicate) -> p.pred_name = pred_name) sp.predicates with
          | None -> unresolved ()
          | Some pred ->
              let p_bindings =
                List.map2 (fun (pn, _) a -> (pn, emit ctx env a)) pred.pred_params rest
              in
              let field_bindings =
                List.map
                  (fun (fname, _) ->
                    (fname, Printf.sprintf "%s.%s" target_js (ts_state_field ~mode:ctx.mode fname)))
                  sp.fields
              in
              let bound = p_bindings @ field_bindings in
              emit ctx bound (states_as_literals sp ~bound (Ears.Elaborate.expr sp pred.pred_body)))
      )

and emit ctx env = function
  | IntLit n -> int_lit ~mode:ctx.mode n
  | BoolLit b -> string_of_bool b
  | StringLit s | StateLit s | QualState (_, s) | EnumLit (_, s) -> string_lit s
  | Var v -> var ctx env v
  | Not a -> Printf.sprintf "!%s" (operand ctx env 5 a)
  | In (k, Var pop) when is_pop ctx pop ->
      Printf.sprintf "hasKey(world.%s, %s)" (ts_field ~mode:ctx.mode pop)
        (key_js ctx (emit ctx env) k)
  | In (k, coll) -> Printf.sprintf "%s.includes(%s)" (operand ctx env 6 coll) (element ctx env k)
  | Index (Var pop, k) when is_pop ctx pop ->
      Printf.sprintf "world.%s[%s]" (ts_field ~mode:ctx.mode pop) (key_js ctx (emit ctx env) k)
  | Index (m_e, k) -> Printf.sprintf "%s[%s]" (operand ctx env 6 m_e) (key_js ctx (emit ctx env) k)
  | FieldAccess (base, f) -> (
      let field = ts_state_field ~mode:ctx.mode f in
      match Option.map (fun (c, sp) -> (c, sp, field_scope sp f)) (member_of ctx base) with
      | Some (c, sp, Some states) ->
          (* A field of some states only: the system checker proves the
             rule pins the member to them *)
          Printf.sprintf "(%s as Extract<%s.%sState, { readonly tag: %s }>).%s" (emit ctx env base)
            c.spec_alias sp.domain
            (String.concat " | " (List.map string_lit states))
            field
      | Some (_, _, None) | None -> Printf.sprintf "%s.%s" (operand ctx env 6 base) field)
  | BinOp (Implies, l, r) -> emit ctx env (BinOp (Or, Not l, r))
  | BinOp (op, l, r) -> (
      match (Ts_operators.infix op, Ts_operators.euclidean op) with
      | Some (symbol, lp, rp), _ ->
          Printf.sprintf "%s %s %s" (operand ctx env lp l) symbol (operand ctx env rp r)
      | None, Some fn -> Printf.sprintf "%s(%s, %s)" fn (emit ctx env l) (emit ctx env r)
      | None, None -> invalid_arg "System_ts_expr: Implies is rewritten to Or before it is printed")
  | Quant (q, v, pop, body) ->
      let meth = match q with All -> "every" | Any -> "some" in
      let ctx = { ctx with members = (v, pop) :: ctx.members } in
      if Ears.System_ast.uses_as_key v body then
        let key = v ^ "Key" in
        Printf.sprintf "Object.entries(world.%s).%s(([%s, %s]) => %s)" (ts_field ~mode:ctx.mode pop)
          meth key v
          (emit { ctx with member_keys = (v, key) :: ctx.member_keys } ((v, v) :: env) body)
      else
        Printf.sprintf "Object.values(world.%s).%s((%s) => %s)" (ts_field ~mode:ctx.mode pop) meth v
          (emit ctx ((v, v) :: env) body)
  | Call (fn, args) -> (
      match method_of fn with
      | Some pred_name -> predicate_call ctx env ~pred_name args
      | None -> Printf.sprintf "%s(%s)" fn (String.concat ", " (List.map (emit ctx env) args)))

(* An element a collection is tested for: a member stands for its key, a string in the world's
   records, so an Int key is converted back *)
and element ctx env k =
  let int_keyed v =
    match Option.bind (List.assoc_opt v ctx.members) (find_component ctx.sys) with
    | Some { kind = Many { key; _ }; _ } -> key = TInt
    | Some { kind = One; _ } | None -> false
  in
  match member_key ctx k with
  | Some (v, key) -> if int_keyed v then Printf.sprintf "BigInt(%s)" key else key
  | None -> emit ctx env k

and var ctx env v =
  match List.assoc_opt v env with
  | Some expr -> expr
  | None ->
      if List.mem_assoc v ctx.ev_params then "event." ^ ts_field ~mode:ctx.mode v
      else if List.exists (fun (c : component) -> c.name = v) ctx.sys.components then
        "world." ^ ts_field ~mode:ctx.mode v
      else v

and operand ctx env min_prec expr =
  let s = emit ctx env expr in
  if Ts_operators.precedence expr < min_prec then "(" ^ s ^ ")" else s

(* [e] over the world and the event, [bound_vars] being the variables a
   rule binds to the TS expressions that stand for them *)
let emit_expr ?(member_keys = []) ctx ~bound_vars ~members e =
  emit
    { ctx with members = members @ ctx.members; member_keys = member_keys @ ctx.member_keys }
    bound_vars e
