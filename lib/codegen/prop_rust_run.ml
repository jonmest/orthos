open Ears.Ast
open Model.Ir
open Rust_syntax

(* The commands a transition may not emit from a state *)
let command_boundary (model : model) =
  let state_ty = model.domain ^ "State" and cmd_ty = model.domain ^ "Command" in
  let check (f : forbid_emit) =
    let emits =
      String.concat " || " (List.map (fun c -> Printf.sprintf "c.name() == %S" c) f.forbid_commands)
    in
    braces
      (Printf.sprintf "if prev.status() == Status::%s && cmds.iter().any(|c| %s) {" f.forbid_state
         emits)
      (Layout.linef "violations.push(%S);" f.forbid_rule_id)
  in
  Layout.concat
    [
      braces
        (Printf.sprintf
           "pub fn check_command_boundary(prev: &%s, cmds: &[%s]) -> Vec<&'static str> {" state_ty
           cmd_ty)
        (Layout.concat
           [
             Layout.line "let mut violations = Vec::new();";
             (if model.forbid_emits <> [] then Layout.concat (List.map check model.forbid_emits)
              else Layout.line "let _ = (prev, cmds);");
             Layout.line "violations";
           ]);
      Layout.blank;
    ]

let contract_checks (model : model) =
  Layout.concat
    (List.map
       (fun (f : fn_decl) ->
         Layout.concat
           [
             Layout.linef "let %s_v = check_%s_contract(fns, &%s_samples());" f.fn_name f.fn_name
               f.fn_name;
             Layout.linef "assert!(%s_v.is_empty(), \"%s breaks its contract: {:?}\", %s_v);"
               f.fn_name f.fn_name f.fn_name;
           ])
       model.fns)

(* One random step, run twice to check determinism, and the checks on what it did *)
let step_checks (model : model) ~extra_args =
  let outcome_ty = model.domain ^ "Outcome" in
  let transitioned =
    braces
      (Printf.sprintf "%s::Transitioned { state: next, commands, .. } => {" outcome_ty)
      (Layout.concat
         [
           Layout.line "let cmd_errs = check_command_boundary(&state, &commands);";
           Layout.line "assert!(cmd_errs.is_empty(), \"forbidden command: {:?}\", cmd_errs);";
           Layout.line "let encoded = encode(&next);";
           Layout.linef "let restored = restore(encoded%s);" extra_args;
           Layout.line
             "assert!(restored.is_ok(), \"invariant/restore check failed: {:?}\", restored);";
           Layout.line "state = next;";
         ])
  in
  let unchanged =
    braces
      (Printf.sprintf
         "%s::Rejected { state: s, .. } | %s::Ignored { state: s, .. } | %s::Unhandled { state: s \
          } => {"
         outcome_ty outcome_ty outcome_ty)
      (Layout.line "assert_eq!(s, state, \"non-transition changed state\");")
  in
  let violated =
    Layout.when_ (has_fns model) (fun () ->
        braces
          (Printf.sprintf "%s::ContractViolated { violation, .. } => {" outcome_ty)
          (Layout.line "panic!(\"contract violation during property test: {:?}\", violation);"))
  in
  braces "for _ in 0..steps_per_seed {"
    (Layout.concat
       [
         Layout.line "let ev = random_event(&mut rng);";
         Layout.linef "let r1 = step(&state, ev.clone()%s);" extra_args;
         Layout.linef "let r2 = step(&state, ev%s);" extra_args;
         Layout.line "assert_eq!(r1, r2, \"non-deterministic step at seed {}\", seed);";
         braces "match r1 {" (Layout.concat [ transitioned; unchanged; violated ]);
         Layout.line "total += 1;";
       ])

let property_runner ~core_crate (model : model) =
  let has_events = rules_by_event model.event_rules <> [] in
  let extra_params =
    (if has_configs model then Printf.sprintf ", config: &%s::%sConfig" core_crate model.domain
     else "")
    ^
    if has_fns model then Printf.sprintf ", fns: &dyn %s::%sFunctions" core_crate model.domain
    else ""
  in
  let extra_args =
    (if has_configs model then ", config" else "") ^ if has_fns model then ", fns" else ""
  in
  Layout.concat
    [
      braces
        (Printf.sprintf
           "pub fn run_core_property_tests(initial: &%sState%s, seeds: u64, steps_per_seed: usize) \
            -> usize {"
           model.domain extra_params)
        (Layout.concat
           [
             contract_checks model;
             Layout.line "let mut total = 0usize;";
             (if has_events then
                braces "for seed in 1..=seeds {"
                  (Layout.concat
                     [
                       Layout.line "let mut rng = Rng::new(seed);";
                       Layout.line "let mut state = initial.clone();";
                       step_checks model ~extra_args;
                     ])
              else Layout.line "let _ = (initial, seeds, steps_per_seed);");
             Layout.line "total";
           ]);
    ]
