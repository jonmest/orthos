open Ears.Ast
open Model.Ir
open Layout

let command_boundary ~(model : model) =
  concat
    [
      line
        "let check_command_boundary (prev : Core.state) (cmds : Core.command list) : string list =";
      indent ~by:2
        (if model.forbid_emits = [] then concat [ line "ignore (prev, cmds);"; line "[]" ]
         else
           concat
             [
               line "let violations = ref [] in";
               concat
                 (List.map
                    (fun f ->
                      let checks =
                        String.concat " || "
                          (List.map
                             (fun c -> Printf.sprintf "Core.command_name c = %S" c)
                             f.forbid_commands)
                      in
                      concat
                        [
                          linef
                            "if Core.status prev = Core.%s && List.exists (fun c -> %s) cmds then"
                            f.forbid_state checks;
                          linef "  violations := %S :: !violations;" f.forbid_rule_id;
                        ])
                    model.forbid_emits);
               line "List.rev !violations";
             ]);
      blank;
    ]

let contract_check (f : fn_decl) =
  concat
    [
      linef "(match Core.check_%s_contract fns Core.%s_samples with" f.fn_name f.fn_name;
      line " | [] -> ()";
      linef " | _ -> failwith \"%s breaks its contract\");" f.fn_name;
    ]

(* One step of a random walk: determinism, the command boundary, [restore] of what it transitions
   to and the immutability of what it does not *)
let step_checks ~(model : model) ~extra_args =
  concat
    [
      line "let ev = random_event rng in";
      linef "let r1 = Core.step !state ev%s in" extra_args;
      linef "let r2 = Core.step !state ev%s in" extra_args;
      line "if r1 <> r2 then failwith (Printf.sprintf \"non-deterministic step at seed %d\" seed);";
      line "(match r1 with";
      line " | Core.Transitioned { state = next; commands; _ } ->";
      indent ~by:5
        (concat
           [
             line "(match check_command_boundary !state commands with";
             line " | [] -> ()";
             line " | errs -> failwith (\"forbidden command: \" ^ String.concat \", \" errs));";
             line "let encoded = Core.encode next in";
             linef "(match Core.restore encoded%s with" extra_args;
             line " | Ok _ -> ()";
             line " | Error _ -> failwith \"invariant/restore check failed\");";
             line "state := next";
           ]);
      line
        " | Core.Rejected { state = s; _ } | Core.Ignored { state = s; _ } | Core.Unhandled { \
         state = s } ->";
      line "     if s <> !state then failwith \"non-transition changed state\"";
      when_ (has_fns model) (fun () ->
          line " | Core.Contract_violated _ -> failwith \"contract violation during property test\"");
      line ");";
      line "incr total";
    ]

let random_walks ~model ~extra_args =
  concat
    [
      line "for seed = 1 to seeds do";
      indent ~by:2
        (concat
           [
             line "let rng = make_rng seed in";
             line "let state = ref initial in";
             line "for _ = 1 to steps_per_seed do";
             indent ~by:2 (step_checks ~model ~extra_args);
             line "done";
           ]);
      line "done;";
    ]

let runner ~(model : model) =
  let extra_params =
    (if has_configs model then " (config : Core.config)" else "")
    ^ if has_fns model then " (fns : Core.functions)" else ""
  in
  let extra_args =
    (if has_configs model then " config" else "") ^ if has_fns model then " fns" else ""
  in
  concat
    [
      linef
        "let run_core_property_tests ?(seeds = 50) ?(steps_per_seed = 100) (initial : \
         Core.state)%s ="
        extra_params;
      indent ~by:2
        (concat
           [
             concat (List.map contract_check model.fns);
             line "let total = ref 0 in";
             (if rules_by_event model.event_rules <> [] then random_walks ~model ~extra_args
              else line "ignore (initial, seeds, steps_per_seed);");
             line "!total";
           ]);
    ]

let generate ?(core_module = "Core") (model : model) : string =
  render
    (concat
       [
         text (Header.line ~style:Ocaml ~target:"ocaml-test" model);
         linef "(* Property-based core tests for %s (CORE-05, zero external dependencies) *)"
           model.domain;
         blank;
         linef "module Core = %s" core_module;
         blank;
         text Runtime.ocaml_prop_rng;
         blank;
         Prop_ocaml_random.random_event ~model;
         command_boundary ~model;
         runner ~model;
       ])
