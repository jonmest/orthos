open Ast

(* A definitions file's own names, qualified with the alias it is imported
   under: its constants and predicates read each other unqualified *)
let qualify_definitions alias (d : definitions) =
  let consts = List.map (fun c -> c.const_name) d.def_consts in
  let predicates = List.map (fun p -> p.pred_name) d.def_predicates in
  let rename ~params =
    map_expr (function
      | Var v when List.mem v consts && not (List.mem v params) -> Var (qualify alias v)
      | Call (fn, args) when List.mem fn predicates -> Call (qualify alias fn, args)
      | ( Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
        | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
          e)
  in
  ( List.map
      (fun c ->
        {
          c with
          const_name = qualify alias c.const_name;
          const_value = rename ~params:[] c.const_value;
        })
      d.def_consts,
    List.map
      (fun p ->
        {
          p with
          pred_name = qualify alias p.pred_name;
          pred_body = rename ~params:(List.map fst p.pred_params) p.pred_body;
        })
      d.def_predicates )

let spec ~(definitions : (string * definitions) list) (spec : spec) : spec =
  let is_definitions (i : import_decl) = List.mem_assoc i.import_alias definitions in
  let used, imports = List.partition is_definitions spec.imports in
  if used = [] then spec
  else
    let linked =
      List.map
        (fun (i : import_decl) ->
          qualify_definitions i.import_alias (List.assoc i.import_alias definitions))
        used
    in
    let aliases = List.map (fun (i : import_decl) -> i.import_alias) used in
    (* [alias::NAME] parses as a sub-machine's state: here it names a
       constant of the definitions file *)
    let expr =
      map_expr (function
        | QualState (alias, name) when List.mem alias aliases -> Var (qualify alias name)
        | ( Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
          | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
            e)
    in
    let spec = map_spec ~expr ~ty:Fun.id spec in
    {
      spec with
      imports;
      uses = spec.uses @ used;
      consts = List.concat_map fst linked @ spec.consts;
      predicates = List.concat_map snd linked @ spec.predicates;
    }
