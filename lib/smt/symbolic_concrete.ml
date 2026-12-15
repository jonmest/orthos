open Ears.Ast
open Symbolic_context
open Symbolic_state

let rec default_value_expr t = function
  | TNamed n -> default_value_expr t n.named_base
  | TInt -> int t 0
  | TBool -> Z3.Boolean.mk_false t.ctx
  | TString | TRef _ -> Z3.Seq.mk_string t.ctx ""
  | TState _ -> int t 0
  | TEnum e -> (
      match (enum_sort t e).values with
      | (_, z) :: _ -> z
      | [] ->
          invalid_arg
            ("Symbolic.default_value_expr: the parser rejects enum " ^ e ^ " without values"))
  | TSet et -> Z3.Z3Array.mk_const_array t.ctx (sort_of_ty t et) (Z3.Boolean.mk_false t.ctx)
  | TMap (kt, vt) -> Z3.Z3Array.mk_const_array t.ctx (sort_of_ty t kt) (default_value_expr t vt)

let rec value_expr t ty (v : Ears.Finding.value) =
  let open Ears.Finding in
  match (ty, v) with
  | TNamed n, _ -> value_expr t n.named_base v
  | TInt, Int n -> int t n
  | TBool, Bool b -> Z3.Boolean.mk_val t.ctx b
  | TString, String s -> Z3.Seq.mk_string t.ctx s
  | TState _, State s -> state_value t s
  | TRef _, State s -> Z3.Seq.mk_string t.ctx s
  | TEnum e, Enum (_, name) -> enum_value t e name
  | TEnum e, State name -> enum_value t e name
  | TSet et, Set xs ->
      let empty = Z3.Z3Array.mk_const_array t.ctx (sort_of_ty t et) (Z3.Boolean.mk_false t.ctx) in
      List.fold_left
        (fun arr x -> Z3.Z3Array.mk_store t.ctx arr (value_expr t et x) (Z3.Boolean.mk_true t.ctx))
        empty xs
  | TMap (kt, vt), Map kvs ->
      let empty = Z3.Z3Array.mk_const_array t.ctx (sort_of_ty t kt) (default_value_expr t vt) in
      List.fold_left
        (fun arr (k, v) -> Z3.Z3Array.mk_store t.ctx arr (value_expr t kt k) (value_expr t vt v))
        empty kvs
  | _ ->
      invalid_arg
        (Printf.sprintf "Symbolic.value_expr: value %s does not match type %s"
           (Ears.Finding.string_of_value v) (string_of_ty ty))

let constrain_state t (state : state) (witness : Ears.Finding.witness) =
  let ctx = t.ctx in
  let eq a b = Z3.Boolean.mk_eq ctx a b in
  let field_constraints (name, ty) =
    match List.assoc_opt name witness with
    (* A payload field outside its states: the witness has no value for it *)
    | None when is_payload_field t.spec name -> []
    | None -> invalid_arg ("Symbolic.constrain_state: missing field " ^ name)
    | Some v -> (
        match (ty, v) with
        | TMap (TEnum e, vt), Ears.Finding.Map kvs ->
            List.map
              (fun (ev, _) ->
                let v_entry =
                  match
                    List.find_opt
                      (fun (k, _) ->
                        match k with
                        | Ears.Finding.Enum (_, kv) -> kv = ev
                        | Ears.Finding.String kv -> kv = ev
                        | Ears.Finding.Int _ | Bool _ | State _ | Set _ | Map _ | Opaque _ -> false)
                      kvs
                  with
                  | Some (_, v) -> v
                  | None ->
                      invalid_arg
                        (Printf.sprintf "Symbolic.constrain_state: missing enum key %s.%s in %s" e
                           ev name)
                in
                eq (term state (entry_name name ev)) (value_expr t vt v_entry))
              (enum_sort t e).values
        | TMap (kt, TRef alias), Ears.Finding.Map kvs ->
            let empty_base =
              Z3.Z3Array.mk_const_array ctx (sort_of_ty t kt) (Z3.Seq.mk_string ctx "")
            in
            let empty_keys =
              Z3.Z3Array.mk_const_array ctx (sort_of_ty t kt) (Z3.Boolean.mk_false ctx)
            in
            let empty_status = Z3.Z3Array.mk_const_array ctx (sort_of_ty t kt) (absent_status t) in
            let keys, statuses =
              List.fold_left
                (fun (ks, ss) (k, v) ->
                  let zk = value_expr t kt k in
                  let st =
                    match v with
                    | Ears.Finding.State s -> qual_state_value t alias s
                    | Ears.Finding.Int _ | Bool _ | String _ | Enum _ | Set _ | Map _ | Opaque _ ->
                        invalid_arg ("Symbolic.constrain_state: expected State for TRef in " ^ name)
                  in
                  ( Z3.Z3Array.mk_store ctx ks zk (Z3.Boolean.mk_true ctx),
                    Z3.Z3Array.mk_store ctx ss zk st ))
                (empty_keys, empty_status) kvs
            in
            [
              eq (term state name) empty_base;
              eq (term state (keys_name name)) keys;
              eq (term state (status_name name)) statuses;
            ]
        | TMap (kt, _), Ears.Finding.Map kvs ->
            let empty_keys =
              Z3.Z3Array.mk_const_array ctx (sort_of_ty t kt) (Z3.Boolean.mk_false ctx)
            in
            let keys =
              List.fold_left
                (fun ks (k, _) ->
                  Z3.Z3Array.mk_store ctx ks (value_expr t kt k) (Z3.Boolean.mk_true ctx))
                empty_keys kvs
            in
            [ eq (term state name) (value_expr t ty v); eq (term state (keys_name name)) keys ]
        | (TInt | TBool | TString | TState _ | TSet _ | TRef _ | TEnum _ | TNamed _), _
        | TMap _, (Ears.Finding.Int _ | Bool _ | String _ | State _ | Enum _ | Set _ | Opaque _) ->
            [ eq (term state name) (value_expr t ty v) ])
  in
  Z3.Boolean.mk_and ctx (List.concat_map field_constraints t.spec.fields)
