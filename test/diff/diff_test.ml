(* Differential testing of Orthos across all targets (TRUST-01).
   Runs concrete random walks through:
     1. Compiled TypeScript core (node)
     2. Compiled Rust core (rustc -D warnings)
     3. Compiled OCaml core (ocamlopt -warn-error +a)
     4. Orthos concrete trace step evaluator (Traces.Trace.eval_step)
        + ITF trace verification (Traces.Trace.verify_trace)
     5. Z3 concrete step check + post-state uniqueness (Smt.Transition_system)
   and fails loudly with a minimized concrete reproducer on any divergence. *)

open Ears.Ast

(* --- Spec loading (with imports) --- *)

(* A spec file, linked with the definitions files it imports, and the
   specs it imports; [None] for a definitions file, which has no code of
   its own *)
let load_spec_file path : (spec * (string * spec) list) option =
  let parse file =
    match Ears.Parse.source_of_file file with
    | Ok source -> source
    | Error e ->
        Alcotest.fail
          (Printf.sprintf "Parse error in %s: %s" file (Ears.Parse.string_of_error ~file e))
  in
  match parse path with
  | Definitions _ -> None
  | Spec spec ->
      let dir = Filename.dirname path in
      let loaded =
        List.map
          (fun (imp : import_decl) ->
            (imp.import_alias, parse (Filename.concat dir imp.import_path)))
          spec.imports
      in
      let definitions =
        List.filter_map (function a, Definitions d -> Some (a, d) | _, Spec _ -> None) loaded
      in
      let imported =
        List.filter_map (function a, Spec s -> Some (a, s) | _, Definitions _ -> None) loaded
      in
      let spec = Ears.Link.spec ~definitions spec in
      let errors =
        Ears.Typecheck.check ~imported_specs:imported spec
        |> List.filter (fun (f : Ears.Finding.finding) -> f.severity = Error)
      in
      if errors <> [] then
        Alcotest.fail
          (Printf.sprintf "Type errors in %s:\n%s" path
             (String.concat "\n" (List.map (Ears.Finding.format_finding ~file:path) errors)));
      Some (spec, imported)

let load_spec_string ~name src : spec * (string * spec) list =
  let spec =
    match Ears.Parse.spec_of_string src with
    | Ok s -> s
    | Error e ->
        Alcotest.fail
          (Printf.sprintf "Parse error in %s: %s" name (Ears.Parse.string_of_error ~file:name e))
  in
  let errors =
    Ears.Typecheck.check spec |> List.filter (fun (f : Ears.Finding.finding) -> f.severity = Error)
  in
  if errors <> [] then
    Alcotest.fail
      (Printf.sprintf "Type errors in %s:\n%s" name
         (String.concat "\n" (List.map (Ears.Finding.format_finding ~file:name) errors)));
  (spec, [])

(* --- Differential comparison for one walk --- *)

type oracle_outputs = {
  trace : Oracle.step_record list;
  ts : Oracle.step_record list option;
  rust : Oracle.step_record list option;
  ocaml : Oracle.step_record list option;
  z3 : Oracle.step_record list;
}

let find_first_divergence (spec : spec) (outs : oracle_outputs) : (int * string) option =
  let n = List.length outs.trace in
  let check_oracle ~name ~check_reason = function
    | None -> None
    | Some steps ->
        if List.length steps <> n then
          Some (0, Printf.sprintf "%s returned %d steps, expected %d" name (List.length steps) n)
        else
          let rec loop i =
            if i >= n then None
            else
              let expected = List.nth outs.trace i in
              let actual = List.nth steps i in
              if Oracle.records_equal ~check_reason spec expected actual then loop (i + 1)
              else
                Some
                  ( i,
                    Printf.sprintf
                      "Divergence at step %d between Trace.eval_step and %s:\n  Trace: %s\n  %s: %s"
                      i name
                      (Oracle.string_of_record expected)
                      name (Oracle.string_of_record actual) )
          in
          loop 0
  in
  let checks =
    [
      ("TypeScript", true, outs.ts);
      ("Rust", true, outs.rust);
      ("OCaml", true, outs.ocaml);
      ("Z3", false, Some outs.z3);
    ]
  in
  List.find_map (fun (name, check_reason, steps) -> check_oracle ~name ~check_reason steps) checks

(* Run a single walk through all oracles (used during minimization) *)
let check_single_walk ~imported_specs (spec : spec) (model : Model.Ir.model)
    (init_state : Oracle.state_vals) (events : Oracle.event_input list) : (unit, string) result =
  match Oracle.run_trace_eval spec ~initial:init_state events with
  | Error msg -> Error msg
  | Ok trace_steps -> (
      let run_one target =
        match Drivers.run_target spec model [ (init_state, events) ] target with
        | Drivers.Ran [ steps ] -> Ok (Some steps)
        | Drivers.Ran _ -> Error (Drivers.target_name target ^ " returned wrong walk count")
        | Drivers.Skipped _ -> Ok None
        | Drivers.Failed msg -> Error msg
      in
      let ( let* ) = Result.bind in
      let* ts = run_one Drivers.Ts in
      let* rust = run_one Drivers.Rust in
      let* ocaml = run_one Drivers.Ocaml in
      let* z3 = Oracle.run_z3_oracle ~imported_specs spec ~initial:init_state events trace_steps in
      let outs = { trace = trace_steps; ts; rust; ocaml; z3 } in
      match find_first_divergence spec outs with
      | Some (_, msg) -> Error msg
      | None -> Oracle.verify_walk_itf spec ~initial:init_state trace_steps)

let format_reproducer ~spec_name ~(initial : Oracle.state_vals) (events : Oracle.event_input list)
    (reason : string) : string =
  let ev_lines =
    List.mapi (fun i ev -> Printf.sprintf "  %d. %s" (i + 1) (Oracle.string_of_event ev)) events
    |> String.concat "\n"
  in
  Printf.sprintf
    "Differential test failure on %s!\n\n\
     Minimal reproducer (%d step(s)):\n\
     Initial state:\n\
    \  %s\n\
     Events:\n\
     %s\n\n\
     Failure:\n\
     %s\n"
    spec_name (List.length events) (Oracle.string_of_state initial) ev_lines reason

(* Run a batch of walks for one spec: compiles TS/Rust/OCaml once for all walks,
   then verifies every step against Trace.eval_step, Trace.verify_trace, and Z3.
   On any divergence, minimizes the failing walk and fails loudly. *)
let differential_check_spec ~spec_name ~imported_specs (spec : spec) ~num_inits ~steps_per_walk
    ~seed_base =
  let model = Model.Ir.of_spec ~imported_specs spec in
  let inits = Oracle.synthesize_initial_states ~imported_specs spec ~count:num_inits in
  if inits = [] then Alcotest.fail (Printf.sprintf "%s: Z3 found no valid initial state" spec_name);
  let walks =
    List.mapi
      (fun i initial ->
        let events =
          Walk.generate_walk ~imported_specs spec
            ~seed:(seed_base + (i * 97))
            ~length:steps_per_walk ~initial
        in
        (initial, events))
      inits
  in
  (* 1. Trace.eval_step *)
  let trace_walks =
    List.mapi
      (fun wi (initial, events) ->
        match Oracle.run_trace_eval spec ~initial events with
        | Ok steps -> steps
        | Error msg -> Alcotest.fail (Printf.sprintf "%s walk %d: %s" spec_name wi msg))
      walks
  in
  (* 2. Compiled target cores (one compilation per target for all walks) *)
  let run_batch target =
    match Drivers.run_target spec model walks target with
    | Drivers.Ran w -> Some w
    | Drivers.Skipped reason ->
        Printf.eprintf "SKIP (%s on %s): %s\n%!" (Drivers.target_name target) spec_name reason;
        None
    | Drivers.Failed msg -> Alcotest.fail (Printf.sprintf "%s: %s" spec_name msg)
  in
  let ts_walks = run_batch Drivers.Ts in
  let rust_walks = run_batch Drivers.Rust in
  let ocaml_walks = run_batch Drivers.Ocaml in
  (* 3. Compare every walk against Trace, TS, Rust, OCaml, Z3, and verify_trace *)
  List.iteri
    (fun wi (initial, events) ->
      let trace = List.nth trace_walks wi in
      let ts = Option.map (fun ws -> List.nth ws wi) ts_walks in
      let rust = Option.map (fun ws -> List.nth ws wi) rust_walks in
      let ocaml = Option.map (fun ws -> List.nth ws wi) ocaml_walks in
      let z3_res = Oracle.run_z3_oracle ~imported_specs spec ~initial events trace in
      let failure =
        match z3_res with
        | Error msg -> Some msg
        | Ok z3 -> (
            let outs = { trace; ts; rust; ocaml; z3 } in
            match find_first_divergence spec outs with
            | Some (_, msg) -> Some msg
            | None -> (
                match Oracle.verify_walk_itf spec ~initial trace with
                | Ok () -> None
                | Error msg -> Some msg))
      in
      match failure with
      | None -> ()
      | Some initial_reason ->
          (* Minimize the failing walk to produce a minimal concrete reproducer *)
          let still_fails sub_events =
            match check_single_walk ~imported_specs spec model initial sub_events with
            | Ok () -> false
            | Error _ -> true
          in
          let min_events = Walk.minimize ~still_fails events in
          let min_reason =
            match check_single_walk ~imported_specs spec model initial min_events with
            | Error r -> r
            | Ok () -> initial_reason
          in
          Alcotest.fail (format_reproducer ~spec_name ~initial min_events min_reason))
    walks

(* --- Locate project root (dune runs tests from _build/default/test/diff) --- *)

let find_project_root () =
  let rec ascend dir =
    if Sys.file_exists (Filename.concat dir "dune-project") then dir
    else
      let parent = Filename.dirname dir in
      if parent = dir then Sys.getcwd () else ascend parent
  in
  ascend (Sys.getcwd ())

let rec collect_ears_files dir =
  if not (Sys.file_exists dir) then []
  else if Sys.is_directory dir then
    Sys.readdir dir |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun name -> collect_ears_files (Filename.concat dir name))
  else if Filename.check_suffix dir ".orthos" then [ dir ]
  else []

(* --- Test cases --- *)

let test_examples () =
  let root = find_project_root () in
  let examples_dir = Filename.concat root "examples" in
  let files = collect_ears_files examples_dir in
  Alcotest.(check bool) "found example specs" true (List.length files >= 8);
  List.iteri
    (fun i path ->
      let rel =
        let prefix = root ^ "/" in
        if String.starts_with ~prefix path then
          String.sub path (String.length prefix) (String.length path - String.length prefix)
        else path
      in
      match load_spec_file path with
      | None -> ()
      | Some (spec, _) when has_fns spec ->
          (* The walk drivers have no implementation of a spec's pure
             functions: its cores are checked by the compile harness (lint
             paths replayed through the TS step with the results they
             record, and the contract checks of every target) *)
          ()
      | Some (spec, imported_specs) ->
          differential_check_spec ~spec_name:rel ~imported_specs spec ~num_inits:2
            ~steps_per_walk:25
            ~seed_base:(1000 + (i * 31)))
    files

let test_path_specs () =
  let root = find_project_root () in
  let paths_dir = Filename.concat root "test/compile/paths" in
  let files = collect_ears_files paths_dir in
  Alcotest.(check bool) "found path specs" true (List.length files >= 4);
  List.iteri
    (fun i path ->
      let name = Filename.basename path in
      match load_spec_file path with
      | None -> ()
      | Some (spec, _) when has_configs spec || has_fns spec ->
          (* The walk drivers pass neither a configuration nor an
             implementation of pure functions: such a spec's cores are
             checked by the compile harness instead (lint paths replayed
             through the TS step, and the create, restore and step checks
             of every target) *)
          ()
      | Some (spec, imported_specs) ->
          differential_check_spec ~spec_name:("paths/" ^ name) ~imported_specs spec ~num_inits:2
            ~steps_per_walk:25
            ~seed_base:(2000 + (i * 31)))
    files

let test_curated_edge_specs () =
  List.iteri
    (fun i (name, src) ->
      let spec, imported_specs = load_spec_string ~name src in
      differential_check_spec ~spec_name:name ~imported_specs spec ~num_inits:2 ~steps_per_walk:35
        ~seed_base:(3000 + (i * 31)))
    Spec_gen.curated_specs

let test_generated_random_specs () =
  for seed = 1 to 4 do
    let name, src = Spec_gen.generate_random_spec ~seed in
    let spec, imported_specs = load_spec_string ~name src in
    differential_check_spec ~spec_name:name ~imported_specs spec ~num_inits:2 ~steps_per_walk:30
      ~seed_base:(4000 + (seed * 53))
  done

(* Explicit regression test for collection equality across all 5 oracles:
   - Set equality regardless of insertion order ({a, b} == {b, a})
   - Partial Map equality regardless of insertion order ({a:1, b:2} == {b:2, a:1})
   - Partial Map inequality when one map holds default value 0 ({a:0} != {})
   - Total Map equality ({A:5, B:7} == {A:5, B:7}) *)
let test_collection_equality_regression () =
  let spec, imported_specs =
    load_spec_string ~name:"edge_collection_equality" Spec_gen.edge_collection_equality
  in
  let model = Model.Ir.of_spec ~imported_specs spec in
  let initial =
    match Oracle.synthesize_initial_states ~imported_specs spec ~count:1 with
    | init :: _ -> init
    | [] -> Alcotest.fail "no initial state for edge_collection_equality"
  in
  let ev name params = { Oracle.ev_name = name; ev_params = params } in
  let events =
    [
      ev "CheckSets" [];
      ev "CheckMaps" [];
      ev "CheckTotalMaps" [];
      ev "AddLeft" [ ("x", Traces.Trace.VString "a") ];
      ev "AddLeft" [ ("x", Traces.Trace.VString "b") ];
      ev "AddRight" [ ("x", Traces.Trace.VString "b") ];
      ev "AddRight" [ ("x", Traces.Trace.VString "a") ];
      ev "CheckSets" [];
      ev "PutM1" [ ("k", Traces.Trace.VString "a"); ("v", Traces.Trace.VInt 0) ];
      ev "CheckMaps" [];
      ev "PutM1" [ ("k", Traces.Trace.VString "a"); ("v", Traces.Trace.VInt 1) ];
      ev "PutM1" [ ("k", Traces.Trace.VString "b"); ("v", Traces.Trace.VInt 2) ];
      ev "PutM2" [ ("k", Traces.Trace.VString "b"); ("v", Traces.Trace.VInt 2) ];
      ev "PutM2" [ ("k", Traces.Trace.VString "a"); ("v", Traces.Trace.VInt 1) ];
      ev "CheckMaps" [];
      ev "PutTM" [ ("slot", Traces.Trace.VEnum "A"); ("v", Traces.Trace.VInt 5) ];
      ev "PutTM" [ ("slot", Traces.Trace.VEnum "B"); ("v", Traces.Trace.VInt 7) ];
      ev "CheckTotalMaps" [];
    ]
  in
  match check_single_walk ~imported_specs spec model initial events with
  | Ok () -> ()
  | Error msg ->
      Alcotest.fail (format_reproducer ~spec_name:"edge_collection_equality" ~initial events msg)

(* Self-test: verify that the walk minimizer shrinks a 20-step failing walk
   down to the exact minimal trigger sequence (2 steps). *)
let test_minimizer_shrinks_reproducer () =
  let mk name n = { Oracle.ev_name = name; ev_params = [ ("x", Traces.Trace.VInt n) ] } in
  let walk =
    [
      mk "Noop" 1;
      mk "Noop" 2;
      mk "Setup" 10;
      mk "Noop" 3;
      mk "Noop" 4;
      mk "Noop" 5;
      mk "Trigger" 42;
      mk "Noop" 6;
      mk "Noop" 7;
    ]
  in
  (* Synthetic divergence: fails iff Setup(10) precedes Trigger(42) *)
  let still_fails evs =
    let rec go saw_setup = function
      | [] -> false
      | ev :: rest ->
          if ev.Oracle.ev_name = "Setup" then go true rest
          else if ev.Oracle.ev_name = "Trigger" && saw_setup then true
          else go saw_setup rest
    in
    go false evs
  in
  let minimal = Walk.minimize ~still_fails walk in
  Alcotest.(check int) "minimized to 2 steps" 2 (List.length minimal);
  Alcotest.(check string) "first step is Setup" "Setup" (List.nth minimal 0).ev_name;
  Alcotest.(check string) "second step is Trigger" "Trigger" (List.nth minimal 1).ev_name

let () =
  Alcotest.run "differential (TRUST-01)"
    [
      ( "examples",
        [ Alcotest.test_case "all examples across TS, Rust, OCaml, Trace, Z3" `Slow test_examples ]
      );
      ( "paths",
        [
          Alcotest.test_case "all path specs across TS, Rust, OCaml, Trace, Z3" `Slow
            test_path_specs;
        ] );
      ( "edge cases",
        [
          Alcotest.test_case "curated edge-case specs" `Slow test_curated_edge_specs;
          Alcotest.test_case "collection equality regression" `Slow
            test_collection_equality_regression;
        ] );
      ( "random specs",
        [
          Alcotest.test_case "generated specs across TS, Rust, OCaml, Trace, Z3" `Slow
            test_generated_random_specs;
        ] );
      ( "minimizer",
        [
          Alcotest.test_case "shrinks failing walk to minimal reproducer" `Quick
            test_minimizer_shrinks_reproducer;
        ] );
    ]
