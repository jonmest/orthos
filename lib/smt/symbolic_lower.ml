open Ears.Ast
open Symbolic_context
open Symbolic_state

type params = (string * Z3.Expr.expr) list

let field_ty t name = List.assoc_opt name t.spec.fields

let rec lower_enum_map t (state : state) (params : params) expr =
  match expr with
  | Var name when not (List.mem_assoc name params) -> (
      match field_ty t name with
      | Some (TMap (TEnum e, vt)) ->
          Some
            ( e,
              vt,
              List.map (fun (v, _) -> (v, term state (entry_name name v))) (enum_sort t e).values )
      | Some (TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _)
      | None ->
          None)
  | Call ("put", [ m; k; v ]) -> (
      match lower_enum_map t state params m with
      | None -> None
      | Some (e, vt, entries) ->
          let zv = lower t state params v in
          let updated =
            match k with
            | EnumLit (e', kv) when e' = e ->
                List.map (fun (vn, z) -> if vn = kv then (vn, zv) else (vn, z)) entries
            | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
            | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
                let zk = lower t state params k in
                List.map
                  (fun (vn, z) ->
                    ( vn,
                      Z3.Boolean.mk_ite t.ctx (Z3.Boolean.mk_eq t.ctx zk (enum_value t e vn)) zv z
                    ))
                  entries
          in
          Some (e, vt, updated))
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

and enum_map_as_array t e vt entries =
  match entries with
  | [] ->
      Z3.Z3Array.mk_const_array t.ctx (enum_sort t e).sort
        (Z3.Expr.mk_const_s t.ctx "_empty" (sort_of_ty t vt))
  | (_, first) :: rest ->
      let base = Z3.Z3Array.mk_const_array t.ctx (enum_sort t e).sort first in
      List.fold_left
        (fun arr (vn, z) -> Z3.Z3Array.mk_store t.ctx arr (enum_value t e vn) z)
        base rest

and partial_map_terms t (state : state) (params : params) = function
  | Var name when not (List.mem_assoc name params) -> (
      match field_ty t name with
      | Some (TMap (kt, vt) as ty) when not (is_total_map ty) ->
          let vals =
            match vt with
            | TRef _ -> term state (status_name name)
            | TInt | TBool | TString | TState _ | TSet _ | TMap _ | TEnum _ | TNamed _ ->
                term state name
          in
          Some (kt, vals, term state (keys_name name))
      | Some (TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _)
      | None ->
          None)
  | Call ("put", [ m; k; v ]) -> (
      match partial_map_terms t state params m with
      | Some (kt, vals, keys) ->
          let zk = lower t state params k in
          let zv = lower t state params v in
          Some
            ( kt,
              Z3.Z3Array.mk_store t.ctx vals zk zv,
              Z3.Z3Array.mk_store t.ctx keys zk (Z3.Boolean.mk_true t.ctx) )
      | None -> None)
  | Call ("set_status", [ m; k; s ]) -> (
      match partial_map_terms t state params m with
      | Some (kt, vals, keys) ->
          let zk = lower t state params k in
          let zs = lower t state params s in
          Some
            ( kt,
              Z3.Z3Array.mk_store t.ctx vals zk zs,
              Z3.Z3Array.mk_store t.ctx keys zk (Z3.Boolean.mk_true t.ctx) )
      | None -> None)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

and lower t (state : state) (params : params) expr =
  let lower = lower t state params in
  let ctx = t.ctx in
  match expr with
  | IntLit n -> int t n
  | BoolLit b -> Z3.Boolean.mk_val ctx b
  | StringLit s -> Z3.Seq.mk_string ctx s
  | StateLit s -> state_value t s
  | QualState (m, s) -> qual_state_value t m s
  | EnumLit (e, v) -> enum_value t e v
  | Quant _ -> invalid_arg "Symbolic.lower: elaboration expands every quantifier"
  | Var v -> (
      match List.assoc_opt v params with
      | Some z -> z
      | None -> (
          match List.assoc_opt v state with
          | Some z -> z
          | None -> (
              match lower_enum_map t state params expr with
              | Some (e, vt, entries) -> enum_map_as_array t e vt entries
              | None -> state_value t v)))
  | Not e -> Z3.Boolean.mk_not ctx (lower e)
  | In (elem, (Var name as coll)) when not (List.mem_assoc name params) -> (
      match field_ty t name with
      | Some (TMap _) -> Z3.Z3Array.mk_select ctx (term state (keys_name name)) (lower elem)
      | Some (TInt | TBool | TString | TState _ | TSet _ | TRef _ | TEnum _ | TNamed _) | None ->
          Z3.Z3Array.mk_select ctx (lower coll) (lower elem))
  | In (elem, coll) -> Z3.Z3Array.mk_select ctx (lower coll) (lower elem)
  | FieldAccess (Index (Var name, key), "status") ->
      Z3.Z3Array.mk_select ctx (term state (status_name name)) (lower key)
  | FieldAccess (base, _) -> lower base
  | Index (m, k) -> (
      match lower_enum_map t state params m with
      | Some (e, _, entries) -> (
          match k with
          | EnumLit (e', kv) when e' = e -> List.assoc kv entries
          | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
          | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ -> (
              let zk = lower k in
              match List.rev entries with
              | [] -> invalid_arg "Symbolic.lower: the parser rejects an enum without values"
              | (_, last) :: rest ->
                  List.fold_left
                    (fun acc (vn, z) ->
                      Z3.Boolean.mk_ite ctx (Z3.Boolean.mk_eq ctx zk (enum_value t e vn)) z acc)
                    last rest))
      | None -> Z3.Z3Array.mk_select ctx (lower m) (lower k))
  | Call (fn, args) -> lower_call t state params fn args
  | BinOp (((Eq | Neq) as op), l, r) ->
      let eq =
        match (lower_enum_map t state params l, lower_enum_map t state params r) with
        | Some (_, _, el), Some (_, _, er) ->
            Z3.Boolean.mk_and ctx (List.map2 (fun (_, a) (_, b) -> Z3.Boolean.mk_eq ctx a b) el er)
        | _ -> (
            match (partial_map_terms t state params l, partial_map_terms t state params r) with
            | Some (kt, vl, kl), Some (_, vr, kr) ->
                let k = Z3.Expr.mk_fresh_const ctx "map_eq_k" (sort_of_ty t kt) in
                let body =
                  Z3.Boolean.mk_implies ctx (Z3.Z3Array.mk_select ctx kl k)
                    (Z3.Boolean.mk_eq ctx (Z3.Z3Array.mk_select ctx vl k)
                       (Z3.Z3Array.mk_select ctx vr k))
                in
                let values_agree =
                  Z3.Quantifier.expr_of_quantifier
                    (Z3.Quantifier.mk_forall_const ctx [ k ] body None [] [] None None)
                in
                Z3.Boolean.mk_and ctx [ Z3.Boolean.mk_eq ctx kl kr; values_agree ]
            | _ -> Z3.Boolean.mk_eq ctx (lower l) (lower r))
      in
      if op = Eq then eq else Z3.Boolean.mk_not ctx eq
  | BinOp (((Lt | Lte | Gt | Gte | And | Or | Implies | Add | Sub | Mul | Div | Mod) as op), l, r)
    -> (
      let zl = lower l and zr = lower r in
      match op with
      | Eq | Neq -> invalid_arg "Symbolic.lower: Eq and Neq are lowered by the arm above"
      | Lt -> Z3.Arithmetic.mk_lt ctx zl zr
      | Lte -> Z3.Arithmetic.mk_le ctx zl zr
      | Gt -> Z3.Arithmetic.mk_gt ctx zl zr
      | Gte -> Z3.Arithmetic.mk_ge ctx zl zr
      | And -> Z3.Boolean.mk_and ctx [ zl; zr ]
      | Or -> Z3.Boolean.mk_or ctx [ zl; zr ]
      | Implies -> Z3.Boolean.mk_implies ctx zl zr
      | Add -> Z3.Arithmetic.mk_add ctx [ zl; zr ]
      | Sub -> Z3.Arithmetic.mk_sub ctx [ zl; zr ]
      | Mul -> Z3.Arithmetic.mk_mul ctx [ zl; zr ]
      | Div -> Z3.Arithmetic.mk_div ctx zl zr
      | Mod -> Z3.Arithmetic.Integer.mk_mod ctx zl zr)

(* The builtins, then a pure function behind its contract *)
and lower_call t (state : state) (params : params) fn args =
  let lower = lower t state params in
  let ctx = t.ctx in
  match (fn, args) with
  | "add", [ s; elem ] -> Z3.Z3Array.mk_store ctx (lower s) (lower elem) (Z3.Boolean.mk_true ctx)
  | "remove", [ s; elem ] ->
      Z3.Z3Array.mk_store ctx (lower s) (lower elem) (Z3.Boolean.mk_false ctx)
  | "put", [ m; k; v ] -> Z3.Z3Array.mk_store ctx (lower m) (lower k) (lower v)
  | fn, [ c; a; b ] when fn = conditional -> Z3.Boolean.mk_ite ctx (lower c) (lower a) (lower b)
  (* The child status lives in the status array; see [update] *)
  | "set_status", [ m; _; _ ] -> lower m
  | fn, args -> (
      match List.assoc_opt fn t.fns with
      | Some f -> Z3.FuncDecl.apply f.decl (List.map lower args)
      | None ->
          invalid_arg
            ("Symbolic.lower: unknown function " ^ fn
           ^ "; the type checker guarantees every call names a declared function"))

(* The state after [updates] and a move to [target]. Updates are
   simultaneous: every right-hand side reads the pre-state. Writing a Map
   key also records the key; [set_status] writes the child's status. *)
let update t (state : state) (params : params) ~target updates : state =
  let lower = lower t state params in
  let mark_key ~target ~source key =
    ( keys_name target,
      Z3.Z3Array.mk_store t.ctx (term state (keys_name source)) key (Z3.Boolean.mk_true t.ctx) )
  in
  let status =
    match target with Goto next_state -> [ (state_field, state_value t next_state) ] | Stay -> []
  in
  let written =
    status
    @ List.concat_map
        (fun (name, rhs) ->
          match (field_ty t name, rhs) with
          | Some (TMap (TEnum e, _)), _ -> (
              match lower_enum_map t state params rhs with
              | Some (_, _, entries) -> List.map (fun (vn, z) -> (entry_name name vn, z)) entries
              | None ->
                  let z = lower rhs in
                  List.map
                    (fun (vn, c) -> (entry_name name vn, Z3.Z3Array.mk_select t.ctx z c))
                    (enum_sort t e).values)
          | Some (TMap (_, TRef _)), Call ("set_status", [ Var m; k; s ]) ->
              let key = lower k in
              [
                (name, lower rhs);
                mark_key ~target:name ~source:m key;
                ( status_name name,
                  Z3.Z3Array.mk_store t.ctx (term state (status_name m)) key (lower s) );
              ]
          | Some (TMap _), Call ("put", [ Var m; k; _ ]) ->
              [ (name, lower rhs); mark_key ~target:name ~source:m (lower k) ]
          | ( ( Some
                  (TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _)
              | None ),
              ( Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
              | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) ) ->
              [ (name, lower rhs) ])
        updates
  in
  List.map
    (fun (name, z) ->
      match List.assoc_opt name written with Some z' -> (name, z') | None -> (name, z))
    state
