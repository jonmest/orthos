open Ears.Ast
open Model.Ir

let of_model (model : model) =
  let in_model ?(param_tys = []) e = (model, param_tys, e) in
  let invariants = List.map (fun i -> in_model i.inv_predicate) model.invariants in
  let initial = Option.map in_model model.initial.init_where |> Option.to_list in
  let configs = List.filter_map (fun c -> Option.map in_model c.config_where) model.configs in
  let fns =
    List.concat_map
      (fun (f : fn_decl) ->
        let param_tys = f.fn_params @ [ (result_name, f.fn_result) ] in
        List.map (in_model ~param_tys) (f.fn_requires @ f.fn_ensures))
      model.fns
  in
  let rules =
    List.concat_map
      (fun (r : event_rule) ->
        let outcome =
          match r.outcome with
          | Transition { updates; commands; _ } ->
              List.map snd updates @ List.concat_map (fun (c : command_emit) -> c.cmd_args) commands
          | Reject _ | Ignore _ -> []
        in
        List.map (in_model ~param_tys:r.params) (Option.to_list r.guard @ outcome))
      model.event_rules
  in
  invariants @ initial @ configs @ fns @ rules

let of_migrations (migrations : Migration_chain.hop list) =
  let migration_exprs (h : Migration_chain.hop) =
    let in_old ?(param_tys = []) e = (h.old_model, param_tys, e) in
    let field_source (f, src) =
      match src with
      | Ears.Migration_plan.Computed e -> [ in_old e ]
      | Host p ->
          let param_tys =
            match List.assoc_opt f h.new_model.fields with Some ty -> [ (f, ty) ] | None -> []
          in
          [ in_old ~param_tys p ]
      | Carried | Empty | Unset -> []
    in
    List.concat_map
      (fun s ->
        List.concat_map
          (fun (c : Ears.Migration_plan.clause) ->
            (Option.to_list c.guard |> List.map in_old) @ List.concat_map field_source c.fields)
          (Ears.Migration_plan.clauses_of h.plan s))
      h.old_model.states
  in
  List.concat_map migration_exprs (Migration_chain.frozen migrations)

let evaluated ~model ~migrations = of_model model @ of_migrations migrations
