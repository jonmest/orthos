open Ears.Ast
open Symbolic_context
open Symbolic_state
open Symbolic_raise

let size ctx z =
  let int n = Z3.Arithmetic.Integer.mk_numeral_i ctx n in
  match Z3.Sort.get_sort_kind (Z3.Expr.get_sort z) with
  | Z3enums.INT_SORT ->
      Some
        (Z3.Boolean.mk_ite ctx
           (Z3.Arithmetic.mk_ge ctx z (int 0))
           z
           (Z3.Arithmetic.mk_unary_minus ctx z))
  | Z3enums.BOOL_SORT -> Some (Z3.Boolean.mk_ite ctx z (int 1) (int 0))
  | _ when Z3.Seq.is_string_sort ctx (Z3.Expr.get_sort z) -> Some (Z3.Seq.mk_seq_length ctx z)
  | _ -> None

let eval model z =
  match Z3.Model.eval model z true with
  | Some v -> v
  | None -> invalid_arg "Symbolic.eval: Z3 completes models, so evaluation always yields a value"

let state_name states z =
  match int_value z with
  | Some i when i >= 0 && i < List.length states -> Some (List.nth states i)
  | Some _ | None -> None

let rec read_value t model ty z : Ears.Finding.value =
  let z = eval model z in
  let opaque () = Ears.Finding.Opaque (Z3.Expr.to_string z) in
  match ty with
  | TNamed n -> read_value t model n.named_base z
  | TInt -> ( match int_value z with Some n -> Int n | None -> opaque ())
  | TState _ -> ( match state_name t.numbering z with Some s -> State s | None -> opaque ())
  | TBool when Z3.Boolean.is_true z -> Bool true
  | TBool when Z3.Boolean.is_false z -> Bool false
  | (TString | TRef _) when Z3.Seq.is_string t.ctx z -> String (Z3.Seq.get_string t.ctx z)
  | TEnum e -> (
      match List.find_opt (fun (_, c) -> Z3.Expr.equal c z) (enum_sort t e).values with
      | Some (v, _) -> Enum (e, v)
      | None -> opaque ())
  | TBool | TString | TRef _ | TSet _ | TMap _ -> opaque ()

let child_status t alias model z : Ears.Finding.value =
  let z = eval model z in
  let states =
    match List.assoc_opt alias t.imported_specs with Some imported -> imported.states | None -> []
  in
  match state_name states z with
  | Some s -> State (alias ^ "::" ^ s)
  | None -> Opaque (Z3.Expr.to_string z)

(* A collection is read at the candidate keys the caller knows could be in
   it; Z3's rendering of array values is not a stable format to parse. *)
let read_field t model (state : state) ~candidates (name, ty) : Ears.Finding.value =
  let select arr key = Z3.Z3Array.mk_select t.ctx arr key in
  let members keys_arr =
    List.filter (fun k -> Z3.Boolean.is_true (eval model (select keys_arr k))) candidates
  in
  match ty with
  | TSet et -> Set (List.map (read_value t model et) (members (term state name)))
  (* A total map is read at every key, in declaration order *)
  | TMap ((TEnum e as kt), vt) ->
      Map
        (List.map
           (fun (v, k) ->
             (read_value t model kt k, read_value t model vt (term state (entry_name name v))))
           (enum_sort t e).values)
  | TMap (kt, vt) ->
      let value k =
        match vt with
        | TRef alias -> child_status t alias model (select (term state (status_name name)) k)
        | TInt | TBool | TString | TState _ | TEnum _ | TNamed _ | TSet _ | TMap _ ->
            read_value t model vt (select (term state name) k)
      in
      Map
        (List.map
           (fun k -> (read_value t model kt k, value k))
           (members (term state (keys_name name))))
  | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ ->
      read_value t model ty (term state name)

let holds_field t model state name =
  match exists_in t state name with
  | None -> true
  | Some held -> Z3.Boolean.is_true (eval model held)

let read_configs t model (state : state) : Ears.Finding.witness =
  List.map
    (fun c -> (c.config_name, read_value t model c.config_ty (term state c.config_name)))
    t.spec.configs

let read_state t model state ~candidates : Ears.Finding.witness =
  List.filter_map
    (fun ((name, _) as f) ->
      if holds_field t model state name then
        Some (name, read_field t model state ~candidates:(candidates name) f)
      else None)
    t.spec.fields
