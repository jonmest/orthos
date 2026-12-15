(* The type of an expression, and the errors in it. *)

open Ast
open Finding
open Suggest
open Vty
open Typecheck_env

let wrong_shape ctx scope what e t =
  error ctx scope TypeMismatch "%s, but `%s` is %s" what (string_of_expr e) (string_of_vty t)

let rec infer ctx scope e : vty =
  match e with
  | IntLit _ -> Num
  | BoolLit _ -> Bool
  | StringLit _ -> Str
  | StateLit s ->
      resolve_state ctx scope s;
      State
  | QualState (m, s) -> infer_qual_state ctx scope m s
  | EnumLit (e, v) -> infer_enum_lit ctx scope e v
  | Quant (q, v, e, body) -> infer_quant ctx scope q v e body
  | Var v -> infer_var ctx scope v
  | Not a ->
      expect ctx scope Bool "operand of `not`" a;
      Bool
  | BinOp (((And | Or | Implies) as op), l, r) ->
      let what = Printf.sprintf "operand of `%s`" (string_of_binop op) in
      expect ctx scope Bool what l;
      expect ctx scope Bool what r;
      Bool
  | BinOp (((Lt | Lte | Gt | Gte | Add | Sub | Mul | Div | Mod) as op), l, r) ->
      infer_arithmetic ctx scope op l r
  | BinOp (((Eq | Neq) as op), l, r) ->
      let tl = infer ctx scope l and tr = infer ctx scope r in
      if not (compatible tl tr) then
        error ctx scope TypeMismatch "cannot compare %s with %s in `%s`%s" (string_of_vty tl)
          (string_of_vty tr)
          (string_of_expr (BinOp (op, l, r)))
          (if is_named tl || is_named tr then "; " ^ mixing_advice else "");
      Bool
  | In (elem, coll) -> infer_in ctx scope elem coll
  | Index (m, k) -> infer_index ctx scope m k
  | FieldAccess (base, f) -> infer_field_access ctx scope base f
  | Call _ as e when Option.is_some (decode_record_lit e) -> (
      match decode_record_lit e with
      | Some (rname, fields) -> infer_record_lit ctx scope rname fields
      | None -> Any)
  | Call (name, args) when is_fn ctx.spec name -> infer_fn_call ctx scope name args
  | Call (fn, args) when Option.is_some (find_predicate fn ctx.spec.predicates) ->
      infer_predicate_call ctx scope fn args
  | Call ((("add" | "remove") as fn), [ s; x ]) -> infer_set_update ctx scope fn s x
  | Call ("put", [ m; k; v ]) -> infer_put ctx scope m k v
  | Call ("set_status", [ m; k; st ]) -> infer_set_status ctx scope m k st
  | Call (fn, args) -> infer_unknown_call ctx scope fn args

and expect ctx scope ty what e =
  let t = infer ctx scope e in
  if not (compatible ty t) then
    error ctx scope TypeMismatch "%s must be %s, but `%s` is %s" what (string_of_vty ty)
      (string_of_expr e) (string_of_vty t)

and infer_all ctx scope es = List.iter (fun e -> ignore (infer ctx scope e)) es

and infer_qual_state ctx scope m s =
  if not (List.mem m ctx.aliases) then (
    error ctx scope UnknownName "unknown import alias %s in %s::%s%s" m m s (suggest m ctx.aliases);
    Any)
  else (
    (match List.assoc_opt m ctx.imported with
    | Some imp when not (List.mem s imp.states) ->
        error ctx scope UnknownName "unknown state %s::%s%s" m s (suggest s imp.states)
    | _ -> ());
    SubState m)

and infer_enum_lit ctx scope e v =
  match find_enum e ctx.spec with
  | None ->
      (* The parser resolves [X::V] to an enum value only for declared enums *)
      Any
  | Some decl ->
      if not (List.mem v decl.enum_values) then
        error ctx scope UnknownName "unknown value %s::%s%s" e v (suggest v decl.enum_values);
      Enum e

and infer_quant ctx scope q v e body =
  let what = match q with All -> "all" | Any -> "any" in
  (match find_enum e ctx.spec with
  | Some _ -> ()
  | None ->
      error ctx scope TypeMismatch
        "`%s %s: %s (...)` ranges over %s, but quantifiers range only over enums%s" what v e e
        (suggest e (List.map (fun d -> d.enum_name) ctx.spec.enums)));
  if
    List.mem_assoc v scope.params || List.mem_assoc v ctx.spec.fields
    || Option.is_some (constant_ty ctx.spec v)
  then
    error ctx scope DuplicateDeclaration
      "the quantified variable %s shadows a field, param, constant or configuration value named \
       %s; rename it"
      v v;
  (* Over a non-enum the variable is [Any]: the mistake is reported once *)
  let vt = match find_enum e ctx.spec with Some _ -> Enum e | None -> Any in
  let scope = { scope with params = (v, vt) :: scope.params } in
  let t = infer ctx scope body in
  if not (compatible Bool t) then
    error ctx scope TypeMismatch "the body of `%s %s: %s` must be Bool, but `%s` is %s" what v e
      (string_of_expr body) (string_of_vty t);
  Bool

and infer_var ctx scope v =
  match List.assoc_opt v scope.params with
  | Some t -> t
  | None -> (
      match (scope.closed, constant_ty ctx.spec v) with
      | Some _, Some t when List.mem v scope.visible -> t
      | Some what, (Some _ | None) ->
          error ctx scope UnknownName "%s reads %s, but it may read only %s%s" what v
            (match scope.visible with
            | [] -> "literals"
            | names -> "literals and " ^ String.concat ", " names)
            (suggest v scope.visible);
          Any
      | None, Some t when not (List.mem_assoc v ctx.spec.fields) -> t
      | None, (Some _ | None) -> (
          match List.assoc_opt v ctx.spec.fields with
          | Some t ->
              check_in_state ctx scope v;
              vty_of_ty t
          | None ->
              if List.mem v ctx.spec.states then State
              else (
                error ctx scope UnknownName "unknown name %s%s" v
                  (suggest v
                     (List.map fst scope.params @ List.map fst ctx.spec.fields @ ctx.spec.states));
                Any)))

(* Linear arithmetic and orderings over Int operands *)
and infer_arithmetic ctx scope op l r =
  let int_const_val e =
    match e with
    | IntLit n -> Some n
    | Var name ->
        List.find_map
          (fun (c : const_decl) ->
            if c.const_name = name then
              match c.const_value with
              | IntLit n -> Some n
              | Var _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
              | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
                  None
            else None)
          ctx.spec.consts
    | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _ | Not _
    | In _ | Index _ | FieldAccess _ | Call _ ->
        None
  in
  (match op with
  | Mul ->
      if Option.is_none (int_const_val l) && Option.is_none (int_const_val r) then
        error ctx scope TypeMismatch
          "`%s`: multiplication requires at least one constant integer operand to keep arithmetic \
           linear and decidable"
          (string_of_expr (BinOp (op, l, r)))
  | Div | Mod -> (
      match int_const_val r with
      | Some 0 ->
          error ctx scope TypeMismatch "`%s`: divisor cannot be zero"
            (string_of_expr (BinOp (op, l, r)))
      | None ->
          error ctx scope TypeMismatch
            "`%s`: %s requires a non-zero constant integer divisor to keep arithmetic linear and \
             decidable"
            (string_of_expr (BinOp (op, l, r)))
            (if op = Div then "division" else "modulo")
      | Some _ -> ())
  | Eq | Neq | And | Or | Implies | Lt | Lte | Gt | Gte | Add | Sub -> ());
  let what = Printf.sprintf "operand of `%s`" (string_of_binop op) in
  let operands = [ (l, infer ctx scope l); (r, infer ctx scope r) ] in
  let shared =
    match
      List.find_map
        (function
          | _, Enum e -> Some e
          | ( _,
              ( Int | Bool | String | State | SubState _ | Ref _ | Named _ | Num | Str | Set _
              | Map _ | Any ) ) ->
              None)
        operands
    with
    | Some e ->
        error ctx scope TypeMismatch
          "`%s` applies %s to values of enum %s, which have no order or arithmetic: compare them \
           with == and !="
          (string_of_expr (BinOp (op, l, r)))
          (string_of_binop op) e;
        Any
    | None -> (
        let wrong = List.filter (fun (_, t) -> not (is_numeric t)) operands in
        List.iter
          (fun (x, t) ->
            error ctx scope TypeMismatch "%s must be Int, but `%s` is %s" what (string_of_expr x)
              (string_of_vty t))
          wrong;
        if wrong <> [] then Any
        else
          let tl = snd (List.nth operands 0) and tr = snd (List.nth operands 1) in
          match unify_unit_op op tl tr with
          | Some t -> t
          | None ->
              error ctx scope TypeMismatch "`%s` mixes %s and %s; %s"
                (string_of_expr (BinOp (op, l, r)))
                (string_of_vty tl) (string_of_vty tr) mixing_advice;
              Any)
  in
  match op with
  | Add | Sub | Mul | Div | Mod -> shared
  | Lt | Lte | Gt | Gte | Eq | Neq | And | Or | Implies -> Bool

and infer_in ctx scope elem coll =
  (match infer ctx scope coll with
  | Set t -> expect ctx scope t "element tested with `in`" elem
  | Map ((Enum _ as k), _) as t ->
      expect ctx scope k "key tested with `in`" elem;
      wrong_shape ctx scope
        (Printf.sprintf
           "a map keyed by an enum is total, so every key is in it: drop the `in` test (%s has \
            type %s)"
           (string_of_expr coll) (string_of_vty t))
        (In (elem, coll))
        Bool
  | Map (k, _) -> expect ctx scope k "key tested with `in`" elem
  | Any -> infer_all ctx scope [ elem ]
  | (Int | Bool | String | State | SubState _ | Ref _ | Enum _ | Named _ | Num | Str) as t ->
      infer_all ctx scope [ elem ];
      wrong_shape ctx scope "`in` expects a Set or Map" coll t);
  Bool

and infer_index ctx scope m k =
  match infer ctx scope m with
  | Map (kt, vt) ->
      expect ctx scope kt "map key" k;
      vt
  | Any ->
      infer_all ctx scope [ k ];
      Any
  | (Int | Bool | String | State | SubState _ | Ref _ | Enum _ | Named _ | Num | Str | Set _) as t
    ->
      infer_all ctx scope [ k ];
      wrong_shape ctx scope "indexing expects a Map" m t;
      Any

and infer_field_access ctx scope base f =
  match infer ctx scope base with
  | Ref rname -> (
      match find_record rname ctx.spec with
      | Some rd -> (
          match List.assoc_opt f rd.record_fields with
          | Some fty -> vty_of_ty fty
          | None ->
              error ctx scope UnknownName "record %s has no field %s%s" rname f
                (suggest f (List.map fst rd.record_fields));
              Any)
      | None ->
          if f = "status" then SubState rname
          else (
            error ctx scope UnknownName
              "unsupported field access `->%s` (only `->status` is supported)" f;
            Any))
  | Any -> Any
  | (Int | Bool | String | State | SubState _ | Enum _ | Named _ | Num | Str | Set _ | Map _) as t
    ->
      if f = "status" then wrong_shape ctx scope "`->status` expects a sub-machine value" base t
      else
        wrong_shape ctx scope (Printf.sprintf "field access `.%s` expects a record value" f) base t;
      Any

and infer_record_lit ctx scope rname fields =
  match find_record rname ctx.spec with
  | None ->
      infer_all ctx scope (List.map snd fields);
      error ctx scope UnknownType "unknown record type %s%s" rname
        (suggest rname (List.map (fun r -> r.record_name) ctx.spec.records));
      Any
  | Some rd ->
      let rec dup_names seen = function
        | [] -> []
        | x :: rest ->
            if List.mem x seen then x :: dup_names seen rest else dup_names (x :: seen) rest
      in
      List.iter
        (fun dup ->
          error ctx scope DuplicateDeclaration "record literal %s sets field %s twice" rname dup)
        (dup_names [] (List.map fst fields));
      List.iter
        (fun (f, rhs) ->
          match List.assoc_opt f rd.record_fields with
          | None ->
              ignore (infer ctx scope rhs);
              error ctx scope UnknownName "record %s has no field %s%s" rname f
                (suggest f (List.map fst rd.record_fields))
          | Some fty ->
              expect ctx scope (vty_of_ty fty) (Printf.sprintf "field %s of %s" f rname) rhs)
        fields;
      List.iter
        (fun (f, _) ->
          if not (List.mem_assoc f fields) then
            error ctx scope MissingStateField "record literal %s is missing field %s" rname f)
        rd.record_fields;
      Ref rname

and infer_fn_call ctx scope name args =
  let arg_tys = List.map (infer ctx scope) args in
  match find_fn name ctx.spec with
  | None -> Any
  | Some f ->
      (match scope.closed with
      | Some what ->
          error ctx scope UnknownName
            "%s calls pure function %s, but it may not call one: a contract or a declaration is a \
             fixed condition, not a calculation"
            what name
      | None -> ());
      let n = List.length args and m = List.length f.fn_params in
      if n <> m then
        error ctx scope SignatureMismatch "pure function %s takes %d argument%s (%s), got %d" name m
          (if m = 1 then "" else "s")
          (String.concat ", " (List.map fst f.fn_params))
          n
      else check_arguments ctx scope name f.fn_params arg_tys args;
      vty_of_ty f.fn_result

and check_arguments ctx scope callee params arg_tys args =
  List.iter2
    (fun ((pname, pty), t) arg ->
      let pty = vty_of_ty pty in
      if not (compatible pty t) then
        error ctx scope TypeMismatch "argument %s of %s is %s, but `%s` is %s" pname callee
          (string_of_vty pty) (string_of_expr arg) (string_of_vty t))
    (List.combine params arg_tys) args

and infer_predicate_call ctx scope fn args =
  match find_predicate fn scope.callable with
  | None ->
      infer_all ctx scope args;
      (match (scope.in_contract, scope.closed) with
      | true, Some what ->
          error ctx scope UnknownName
            "%s cannot call predicate %s: it may call only predicates that read no field and call \
             no pure function"
            what fn
      | true, None | false, _ ->
          error ctx scope UnknownName
            "%s cannot call predicate %s: a predicate may only call predicates defined before it, \
             so none is recursive"
            (Option.value scope.defining ~default:"this expression")
            fn);
      Bool
  | Some p ->
      let arg_tys = List.map (infer ctx scope) args in
      let n = List.length args and m = List.length p.pred_params in
      if n <> m then
        error ctx scope SignatureMismatch "predicate %s takes %d argument%s (%s), got %d" fn m
          (if m = 1 then "" else "s")
          (String.concat ", " (List.map fst p.pred_params))
          n
      else check_arguments ctx scope fn p.pred_params arg_tys args;
      (* Inlining puts the body where the call is: a param of the caller must not capture a
         field the body reads *)
      List.iter
        (fun f ->
          if List.mem_assoc f scope.params then
            error ctx scope DuplicateDeclaration
              "param %s shadows field %s, which predicate %s reads; rename the param" f f fn
          else check_in_state ctx scope f)
        (predicate_fields ctx.spec p);
      Bool

and infer_set_update ctx scope fn s x =
  match infer ctx scope s with
  | Set t as st ->
      expect ctx scope t (Printf.sprintf "element passed to %s" fn) x;
      st
  | Any ->
      infer_all ctx scope [ x ];
      Any
  | (Int | Bool | String | State | SubState _ | Ref _ | Enum _ | Named _ | Num | Str | Map _) as t
    ->
      infer_all ctx scope [ x ];
      wrong_shape ctx scope (fn ^ " expects a Set") s t;
      Any

and infer_put ctx scope m k v =
  match infer ctx scope m with
  | Map (kt, vt) as mt ->
      expect ctx scope kt "key passed to put" k;
      expect ctx scope vt "value passed to put" v;
      mt
  | Any ->
      infer_all ctx scope [ k; v ];
      Any
  | (Int | Bool | String | State | SubState _ | Ref _ | Enum _ | Named _ | Num | Str | Set _) as t
    ->
      infer_all ctx scope [ k; v ];
      wrong_shape ctx scope "put expects a Map" m t;
      Any

and infer_set_status ctx scope m k st =
  match infer ctx scope m with
  | Map (kt, Ref a) as mt ->
      expect ctx scope kt "key passed to set_status" k;
      expect ctx scope (SubState a) "state passed to set_status" st;
      mt
  | Any | Map (_, Any) ->
      infer_all ctx scope [ k; st ];
      Any
  | ( Int | Bool | String | State | SubState _ | Ref _ | Enum _ | Named _ | Num | Str | Set _
    | Map
        ( _,
          (Int | Bool | String | State | SubState _ | Enum _ | Named _ | Num | Str | Set _ | Map _)
        ) ) as t ->
      infer_all ctx scope [ k; st ];
      wrong_shape ctx scope "set_status expects a Map of sub-machines" m t;
      Any

and infer_unknown_call ctx scope fn args =
  infer_all ctx scope args;
  (match fn with
  | "add" | "remove" | "put" | "set_status" ->
      let arity = match fn with "add" | "remove" -> 2 | _ -> 3 in
      error ctx scope SignatureMismatch "%s takes %d arguments, got %d" fn arity (List.length args)
  | _ ->
      error ctx scope UnknownName "unknown function %s%s" fn
        (suggest fn
           (builtin_functions
           @ List.map (fun p -> p.pred_name) ctx.spec.predicates
           @ List.map (fun f -> f.fn_name) ctx.spec.fns)));
  Any

let check_bool ctx scope what e =
  let t = infer ctx scope e in
  if not (compatible Bool t) then
    error ctx scope TypeMismatch "%s must be Bool, but `%s` is %s" what (string_of_expr e)
      (string_of_vty t)
