(* TYPE-02: information flow. *)

open Ast
open Finding
open Typecheck_env

(* TYPE-02: Information-flow taint check. Labels (@pii, @secret, ...) on
   entity/payload fields and event parameters propagate through state updates
   to a fixed point and must not flow into an `external` command's arguments
   unless that command declares `allows <label>`. *)
let check_information_flow ctx (spec : spec) =
  if spec.external_commands = [] then ()
  else
    let module SSet = Set.Make (String) in
    let field_taint = Hashtbl.create 16 in
    List.iter
      (fun (f, ls) ->
        let prev = Option.value (Hashtbl.find_opt field_taint f) ~default:SSet.empty in
        Hashtbl.replace field_taint f (SSet.union prev (SSet.of_list ls)))
      spec.field_labels;
    let label_of ~param_taint v =
      match List.assoc_opt v param_taint with
      | Some ls -> ls
      | None -> Option.value (Hashtbl.find_opt field_taint v) ~default:SSet.empty
    in
    let expr_labels ~param_taint e =
      fold_expr
        (fun acc x ->
          match var_name x with Some v -> SSet.union acc (label_of ~param_taint v) | None -> acc)
        SSet.empty e
    in
    let param_taint_for ev =
      match List.assoc_opt ev spec.event_param_labels with
      | None -> []
      | Some pls -> List.map (fun (p, ls) -> (p, SSet.of_list ls)) pls
    in
    (* Fixed-point taint propagation through updates *)
    let changed = ref true in
    while !changed do
      changed := false;
      List.iter
        (fun (rule : rule) ->
          match rule.kind with
          | EventDriven { event; outcome = Transition { updates; _ }; _ } ->
              let param_taint = param_taint_for event in
              List.iter
                (fun (lhs, rhs) ->
                  let rhs_ls = expr_labels ~param_taint rhs in
                  let prev = Option.value (Hashtbl.find_opt field_taint lhs) ~default:SSet.empty in
                  let next = SSet.union prev rhs_ls in
                  if not (SSet.equal prev next) then (
                    Hashtbl.replace field_taint lhs next;
                    changed := true))
                updates
          | EventDriven { outcome = Reject _ | Ignore _; _ }
          | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
              ())
        spec.rules
    done;
    (* Check every external command emission *)
    List.iter
      (fun (rule : rule) ->
        match rule.kind with
        | EventDriven { event; outcome = Transition { commands; _ }; _ } ->
            let param_taint = param_taint_for event in
            List.iter
              (fun (cmd : command_emit) ->
                match List.assoc_opt cmd.cmd_name spec.external_commands with
                | None -> ()
                | Some allowed ->
                    let allowed_set = SSet.of_list allowed in
                    List.iter
                      (fun arg ->
                        let ls = expr_labels ~param_taint arg in
                        let leaked = SSet.diff ls allowed_set |> SSet.elements in
                        if leaked <> [] then
                          let labels_str =
                            String.concat ", " (List.map (fun l -> "@" ^ l) leaked)
                          in
                          ctx.report ~ids:[ rule.id ] ~line:(Some rule.line) LabelLeak
                            (Printf.sprintf
                               "external command %s receives %s-labelled data via `%s`, but %s \
                                does not declare `allows %s`"
                               cmd.cmd_name labels_str (string_of_expr arg) cmd.cmd_name
                               (String.concat " | " leaked)))
                      cmd.cmd_args)
              commands
        | EventDriven { outcome = Reject _ | Ignore _; _ }
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
            ())
      spec.rules
