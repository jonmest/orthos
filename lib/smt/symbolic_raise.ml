open Ears.Ast
open Symbolic_context
open Symbolic_state
open Symbolic_lower

(* What a term holds when it is a state index: the states of this spec, or
   of the sub-machine a Map's children run *)
type state_kind = Local | Child of string * string list | Not_a_state

let int_value z =
  if Z3.Arithmetic.is_int_numeral z then
    int_of_string_opt (Z3.Arithmetic.Integer.numeral_to_string z)
  else None

let name_of (state : state) z =
  List.find_map (fun (name, z') -> if Z3.Expr.equal z z' then Some name else None) state

(* The field whose auxiliary array a term is *)
let aux_of t state suffix_name z =
  match name_of state z with
  | Some aux ->
      List.find_map
        (fun (field, _) -> if suffix_name field = aux then Some field else None)
        t.spec.fields
  | None -> None

let enum_entry_of t state z =
  match name_of state z with
  | Some aux ->
      List.find_map
        (fun (field, ty) ->
          match ty with
          | TMap (TEnum e, _) ->
              List.find_map
                (fun (v, _) -> if entry_name field v = aux then Some (field, e, v) else None)
                (enum_sort t e).values
          | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ ->
              None)
        t.spec.fields
  | None -> None

let args = Z3.Expr.get_args

let kind_of t state z =
  match name_of state z with
  | Some name when name = state_field -> Local
  | Some name -> (
      match field_ty t name with
      | Some (TState _) -> Local
      | Some (TInt | TBool | TString | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _) | None -> (
          match enum_entry_of t state z with
          | Some (field, _, _) -> (
              match field_ty t field with
              | Some (TMap (_, TState _)) -> Local
              | Some
                  (TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _)
              | None ->
                  Not_a_state)
          | None -> Not_a_state))
  | None when Z3.Z3Array.is_select z -> (
      match args z with
      | arr :: _ -> (
          match Option.map (field_ty t) (aux_of t state status_name arr) with
          | Some (Some (TMap (_, TRef alias))) ->
              let states =
                match List.assoc_opt alias t.imported_specs with
                | Some imported -> imported.states
                | None -> []
              in
              Child (alias, states)
          | Some
              ( Some
                  (TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _)
              | None )
          | None ->
              Not_a_state)
      | [] -> Not_a_state)
  | None -> Not_a_state

let state_literal t kind z =
  match (kind, int_value z) with
  | Local, Some i when i >= 0 && i < List.length t.numbering ->
      Some (StateLit (List.nth t.numbering i))
  | Child (alias, states), Some i when i >= 0 && i < List.length states ->
      Some (QualState (alias, List.nth states i))
  | (Local | Child _ | Not_a_state), _ -> None

let all f xs =
  List.fold_right
    (fun x acc -> match (f x, acc) with Some y, Some ys -> Some (y :: ys) | _ -> None)
    xs (Some [])

let fold op = function
  | [] -> None
  | first :: rest -> Some (List.fold_left (fun l r -> BinOp (op, l, r)) first rest)

let flip = function
  | Lt -> Gt
  | Lte -> Gte
  | Gt -> Lt
  | Gte -> Lte
  | (Eq | Neq | And | Or | Implies | Add | Sub | Mul | Div | Mod) as op -> op

let enum_literal t z =
  List.find_map
    (fun (enum, { values; _ }) ->
      List.find_map
        (fun (value, c) -> if Z3.Expr.equal c z then Some (EnumLit (enum, value)) else None)
        values)
    t.enums

(* [is-Value(x)], Z3's test for one value of an enumeration sort *)
let enum_test t z =
  if Z3.Expr.get_num_args z <> 1 || Z3.Expr.is_const z then None
  else
    let decl = Z3.Expr.get_func_decl z in
    List.find_map
      (fun (enum, { sort; values }) ->
        List.find_map
          (fun ((value, _), tester) ->
            if Z3.FuncDecl.equal tester decl then Some (EnumLit (enum, value)) else None)
          (List.combine values (Z3.Enumeration.get_tester_decls sort)))
      t.enums

(* An ordering on states (which the spec language does not have) as the states in its range *)
let ordering_as_states t kind op i l =
  let count =
    match kind with
    | Local -> List.length t.numbering
    | Child (_, states) -> List.length states
    | Not_a_state -> 0
  in
  let holds j =
    match op with
    | Lt -> j < i
    | Lte -> j <= i
    | Gt -> j > i
    | Gte -> j >= i
    | Eq | Neq | And | Or | Implies | Add | Sub | Mul | Div | Mod -> false
  in
  let indices = List.filter holds (List.init count Fun.id) in
  Option.bind
    (all (fun j -> state_literal t kind (int t j)) indices)
    (fun states ->
      match fold Or (List.map (fun s -> BinOp (Eq, l, s)) states) with
      | Some e -> Some e
      | None -> Some (BoolLit false))

(* The context a model term is read back in: the spec and the state whose
   variable names the term mentions *)
type reading = { t : Symbolic_context.t; state : state }

let rec go r z =
  if Z3.Boolean.is_true z then Some (BoolLit true)
  else if Z3.Boolean.is_false z then Some (BoolLit false)
  else if Z3.Arithmetic.is_int_numeral z then Option.map (fun n -> IntLit n) (int_value z)
  else if Z3.Seq.is_string r.t.ctx z then Some (StringLit (Z3.Seq.get_string r.t.ctx z))
  else
    match enum_literal r.t z with
    | Some e -> Some e
    | None -> (
        match name_of r.state z with
        | Some name -> (
            if List.mem_assoc name r.t.spec.fields || is_config r.t.spec name then Some (Var name)
            else
              match enum_entry_of r.t r.state z with
              | Some (field, e, v) -> Some (Index (Var field, EnumLit (e, v)))
              | None -> None)
        | None -> compound r z)

and compound r z =
  let a = args z in
  let binary f = match a with [ l; r ] -> f l r | _ -> None in
  if Z3.Boolean.is_and z then Option.bind (all (go r) a) (fold And)
  else if Z3.Boolean.is_or z then Option.bind (all (go r) a) (fold Or)
  else if Z3.Boolean.is_not z then match a with [ x ] -> negate r x | _ -> None
  else if Z3.Boolean.is_implies z then
    binary (fun l y ->
        match (negate r l, go r y) with Some l, Some y -> Some (BinOp (Or, l, y)) | _ -> None)
  else if Z3.Boolean.is_eq z || Z3.Boolean.is_iff z then binary (compare r Eq)
  else if Z3.Boolean.is_distinct z then binary (compare r Neq)
  else if Z3.Arithmetic.is_le z then binary (compare r Lte)
  else if Z3.Arithmetic.is_lt z then binary (compare r Lt)
  else if Z3.Arithmetic.is_ge z then binary (compare r Gte)
  else if Z3.Arithmetic.is_gt z then binary (compare r Gt)
  else if Z3.Arithmetic.is_add z then sum r a
  else if Z3.Arithmetic.is_sub z then Option.bind (all (go r) a) (fold Sub)
  else if Z3.Arithmetic.is_uminus z then
    match a with [ x ] -> Option.map (fun x -> BinOp (Sub, IntLit 0, x)) (go r x) | _ -> None
  else if Z3.Arithmetic.is_mul z then
    match a with
    | [ c; x ] when int_value c = Some (-1) ->
        Option.map (fun x -> BinOp (Sub, IntLit 0, x)) (go r x)
    | _ -> None
    (* The spec language has no [mod] or [div]: a call to an undeclared
       function, which type checking rejects *)
  else if Z3.Arithmetic.is_modulus z then Option.map (fun a -> Call ("mod", a)) (all (go r) a)
  else if Z3.Arithmetic.is_idiv z then Option.map (fun a -> Call ("div", a)) (all (go r) a)
  else if Z3.Boolean.is_ite z && Z3.Boolean.is_bool z then
    match a with
    | [ c; x; y ] -> (
        match (go r c, negate r c, go r x, go r y) with
        | Some c, Some not_c, Some x, Some y ->
            Some (BinOp (Or, BinOp (And, c, x), BinOp (And, not_c, y)))
        | _ -> None)
    | _ -> None
  else if Z3.Z3Array.is_select z then binary (select r)
  else
    match (enum_test r.t z, a) with
    | Some value, [ x ] -> Option.map (fun x -> BinOp (Eq, x, value)) (go r x)
    | Some _, _ | None, _ -> None

(* Z3 writes [a - b] as [a + -1 * b] *)
and sum r = function
  | [] -> None
  | first :: rest ->
      List.fold_left
        (fun acc term ->
          match (acc, args term) with
          | Some l, [ c; x ] when Z3.Arithmetic.is_mul term && int_value c = Some (-1) ->
              Option.map (fun x -> BinOp (Sub, l, x)) (go r x)
          | Some l, _ -> Option.map (fun y -> BinOp (Add, l, y)) (go r term)
          | None, _ -> None)
        (go r first) rest

and select r arr key =
  match (name_of r.state arr, go r key) with
  | Some name, Some k -> (
      match field_ty r.t name with
      | Some (TSet _) -> Some (In (k, Var name))
      | Some (TMap _) -> Some (Index (Var name, k))
      | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _) | None -> (
          match (aux_of r.t r.state keys_name arr, aux_of r.t r.state status_name arr) with
          | Some m, _ -> Some (In (k, Var m))
          | None, Some m -> Some (FieldAccess (Index (Var m, k), "status"))
          | None, None -> None))
  | _ -> None

and negate r z =
  let a = args z in
  let binary op = match a with [ l; y ] -> compare r op l y | _ -> None in
  if Z3.Boolean.is_not z then match a with [ x ] -> go r x | _ -> None
  else if Z3.Boolean.is_eq z && not (Z3.Boolean.is_bool (List.hd a)) then binary Neq
  else if Z3.Arithmetic.is_le z then binary Gt
  else if Z3.Arithmetic.is_lt z then binary Gte
  else if Z3.Arithmetic.is_ge z then binary Lt
  else if Z3.Arithmetic.is_gt z then binary Lte
  else
    match (enum_test r.t z, a) with
    | Some value, [ x ] -> Option.map (fun x -> BinOp (Neq, x, value)) (go r x)
    | Some _, _ | None, _ -> Option.map (fun e -> Not e) (go r z)

(* A comparison, with a numeral on the right; a state index compares
   as the state it names, and an ordering on states (which the spec
   language does not have) as the states in its range *)
and compare r op l y =
  if Z3.Arithmetic.is_int_numeral l && not (Z3.Arithmetic.is_int_numeral y) then
    compare r (flip op) y l
  else
    match (kind_of r.t r.state l, kind_of r.t r.state y, int_value y) with
    | ((Local | Child _) as kind), Not_a_state, Some i -> (
        match op with
        | Eq | Neq ->
            Option.bind (go r l) (fun l ->
                Option.map (fun y -> BinOp (op, l, y)) (state_literal r.t kind y))
        | Lt | Lte | Gt | Gte -> Option.bind (go r l) (fun l -> ordering_as_states r.t kind op i l)
        | And | Or | Implies | Add | Sub | Mul | Div | Mod -> None)
    (* States compare only for equality *)
    | (Local | Child _), (Local | Child _ | Not_a_state), _ | Not_a_state, (Local | Child _), _ -> (
        match op with
        | Eq | Neq -> both r op l y
        | Lt | Lte | Gt | Gte | And | Or | Implies | Add | Sub | Mul | Div | Mod -> None)
    (* Integers: [n > 2] reads better as [n >= 3] *)
    | Not_a_state, Not_a_state, Some i -> (
        match op with
        | Gt -> both r Gte l (int r.t (i + 1))
        | Lt -> both r Lte l (int r.t (i - 1))
        | Eq | Neq | Lte | Gte | And | Or | Implies | Add | Sub | Mul | Div | Mod -> both r op l y)
    | Not_a_state, Not_a_state, None -> both r op l y

and both r op l y =
  match (go r l, go r y) with Some l, Some y -> Some (BinOp (op, l, y)) | _ -> None

let to_expr t (state : state) z = go { t; state } z
