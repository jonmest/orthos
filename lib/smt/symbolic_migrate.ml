open Ears.Ast
open Symbolic_context
open Symbolic_state
open Symbolic_lower
open Symbolic_fns

let migrate ~old_spec:o t (state : state) ~tag ~target fields =
  let fresh = fresh_state t ~tag in
  (* In a migration's expressions a changed configuration value is the
     new one *)
  let changed = new_config_values t in
  let own name = List.filter (fun (n, _) -> is_field_term name n) in
  (* The new field's terms from the old state's terms of [source] *)
  let copy name source =
    List.map
      (fun (aux, _) ->
        let suffix = String.sub aux (String.length name) (String.length aux - String.length name) in
        (aux, term state (source ^ suffix)))
      (own name fresh)
  in
  let values, constraints =
    List.split
      (List.map
         (fun (name, (source : Ears.Migration_plan.source)) ->
           let ty = List.assoc name t.spec.fields in
           match source with
           | Carried -> (copy name name, [])
           (* A collection read whole keeps its keys and child statuses *)
           | Computed (Var v) when List.mem_assoc v o.spec.fields -> (copy name v, [])
           | Computed e -> (
               match ty with
               | TMap (TEnum en, _) -> (
                   match lower_enum_map o state changed e with
                   | Some (_, _, entries) ->
                       (List.map (fun (vn, z) -> (entry_name name vn, z)) entries, [])
                   | None ->
                       let z = lower o state changed e in
                       ( List.map
                           (fun (vn, c) -> (entry_name name vn, Z3.Z3Array.mk_select t.ctx z c))
                           (enum_sort t en).values,
                         [] ))
               | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _
                 ->
                   ((name, lower o state changed e) :: List.remove_assoc name (own name fresh), []))
           | Host p ->
               let bound =
                 match ty with
                 | TMap (TEnum en, vt) ->
                     let entries =
                       List.map
                         (fun (vn, _) -> (vn, term fresh (entry_name name vn)))
                         (enum_sort t en).values
                     in
                     enum_map_as_array t en vt entries
                 | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _
                   ->
                     term fresh name
               in
               (own name fresh, [ lower o state ((name, bound) :: changed) p ])
           | Empty -> (own name fresh, empty_field t fresh (name, ty))
           | Unset -> (own name fresh, []))
         fields)
  in
  let values = List.concat values in
  (* A configuration value the old version also has keeps its value *)
  let carried_configs =
    List.filter_map
      (fun c ->
        match (List.assoc_opt c.config_name changed, find_config c.config_name o.spec) with
        | Some value, _ -> Some (c.config_name, value)
        | None, Some old when same_representation o.spec t.spec old.config_ty c.config_ty ->
            Some (c.config_name, term state c.config_name)
        | None, (Some _ | None) -> None)
      t.spec.configs
  in
  let migrated =
    List.map
      (fun (name, z) ->
        if name = state_field then (name, state_value t target)
        else
          match List.assoc_opt name (values @ carried_configs) with
          | Some z' -> (name, z')
          | None -> (name, z))
      fresh
  in
  (migrated, List.concat constraints @ config_axioms t migrated)
