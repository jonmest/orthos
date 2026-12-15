open Ears.Ast
module Ts = Transition_system

type obligation = { name : string; smt2 : string }

let bad_at ts bad state step =
  match bad with
  | Chc.Bad_state holds -> [ holds state ]
  | Chc.Bad_step holds -> [ Ts.well_formed ts step; holds state step ]

let sanitize_name s =
  String.map
    (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' -> c | _ -> '_')
    s

let emit_obligation sym ~rule_id ~name formulas =
  let ctx = Symbolic.context sym in
  let solver = Z3.Solver.mk_solver ctx None in
  Symbolic.add sym solver formulas;
  let body = Z3.Solver.to_string solver in
  let smt2 =
    Printf.sprintf
      "; Orthos proof obligation: %s / %s\n\
       ; Expected result: unsat\n\
       (set-option :produce-models false)\n\
       %s\n\
       (check-sat)\n\
       (exit)\n"
      rule_id name body
  in
  { name; smt2 }

let export_certificate ts ~rule_id ~assumed bad cert =
  let sym = Ts.symbolic ts in
  let ctx = Symbolic.context sym in
  let s = Symbolic.fresh_state sym ~tag:"cert" in
  let e = Ts.fresh_step ts ~tag:"cert" in
  let holds st =
    Z3.Boolean.mk_and ctx (Symbolic.domain_axioms sym st @ assumed st @ Chc.lemmas cert st)
  in
  let init_ob =
    emit_obligation sym ~rule_id ~name:"init" [ Ts.init ts s; Z3.Boolean.mk_not ctx (holds s) ]
  in
  let step_obs =
    Ts.branches ts s e |> List.filter Ts.changes_state
    |> List.mapi (fun idx (b : Ts.branch) ->
        let branch_label =
          match b.rule with Some r -> sanitize_name r.id | None -> Printf.sprintf "branch_%d" idx
        in
        let name = Printf.sprintf "step_%02d_%s" (idx + 1) branch_label in
        emit_obligation sym ~rule_id ~name
          [ holds s; Ts.well_formed ts e; b.fires; Z3.Boolean.mk_not ctx (holds b.post) ])
  in
  let safe_ob = emit_obligation sym ~rule_id ~name:"safe" (holds s :: bad_at ts bad s e) in
  (init_ob :: step_obs) @ [ safe_ob ]

let check_with_solver ~solver smt2 =
  let tmp = Filename.temp_file "orthos_cert_" ".smt2" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove tmp with Sys_error _ -> ())
    (fun () ->
      Out_channel.with_open_bin tmp (fun oc -> Out_channel.output_string oc smt2);
      try
        let ic, oc, ec =
          Unix.open_process_args_full solver [| solver; tmp |] (Unix.environment ())
        in
        close_out oc;
        let out = String.trim (In_channel.input_all ic) in
        let err = String.trim (In_channel.input_all ec) in
        match Unix.close_process_full (ic, oc, ec) with
        | Unix.WEXITED 0 ->
            let first_line =
              match String.split_on_char '\n' out with line :: _ -> String.trim line | [] -> ""
            in
            if first_line = "unsat" then Ok ()
            else Error (Printf.sprintf "%s returned %S (expected \"unsat\")" solver out)
        | Unix.WEXITED code ->
            let detail = if err <> "" then err else out in
            Error (Printf.sprintf "%s exited with %d: %s" solver code detail)
        | Unix.WSIGNALED sig_num -> Error (Printf.sprintf "%s killed by signal %d" solver sig_num)
        | Unix.WSTOPPED sig_num -> Error (Printf.sprintf "%s stopped by signal %d" solver sig_num)
      with Unix.Unix_error (err, _, _) ->
        Error (Printf.sprintf "cannot run %s: %s" solver (Unix.error_message err)))
