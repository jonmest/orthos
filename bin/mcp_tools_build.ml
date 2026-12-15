open Mcp_run
open Mcp_args
open Mcp_summary
open Mcp_schema

(* The file each target writes, given the spec's file name without extension *)
let generated_suffixes = function
  | "ts" -> Some [ ".ts" ]
  | "ts-sim" -> Some [ ".sim.ts" ]
  | "ts-test" -> Some [ ".prop.test.ts" ]
  | "ocaml" -> Some [ ".ml" ]
  | "rust" -> Some [ ".rs" ]
  | _ -> None

let gen_schema =
  schema ~required:[ "out_dir" ]
    (spec_properties
    @ [
        ( "out_dir",
          string_property "Directory to write the generated files into (created if missing)." );
        ( "target",
          string_property
            "ts (default), ts-sim (deterministic simulator, needs the ts core next to it), ts-test \
             (property tests, needs the ts core next to it), ocaml or rust." );
        ( "with_tests",
          `Assoc
            [
              ("type", `String "boolean");
              ( "description",
                `String "With target ts: also write the property tests next to the core." );
            ] );
        timeout_property;
      ])

let gen_call =
 fun args ->
  to_tool_result
    (let* out_dir = Result.bind (string_arg args "out_dir") (required "out_dir") in
     let* target = string_arg args "target" in
     let target = Option.value target ~default:"ts" in
     let* suffixes =
       Option.to_result (generated_suffixes target)
         ~none:(Printf.sprintf "unsupported target %S (ts, ts-sim, ts-test, ocaml, rust)" target)
     in
     let with_tests = Yojson.Safe.Util.member "with_tests" args = `Bool true in
     let* timeout = timeout_of args in
     with_spec args (fun ~scrub path ->
         let base = String.lowercase_ascii (Filename.remove_extension (Filename.basename path)) in
         let out_file = Filename.concat out_dir (base ^ List.hd suffixes) in
         let tests_file = Filename.concat out_dir (base ^ ".prop.test.ts") in
         let* () = make_dir out_dir in
         let cli_args =
           [ "gen"; "--format"; "json"; "--target"; target; "-o"; out_file ]
           @ (if with_tests then [ "--with-tests" ] else [])
           @ [ path ]
         in
         match report_result ~scrub (run_cli ~timeout cli_args) with
         | { Mcp.structured = Some (`Assoc fields); content = summary :: _; is_error = false } as r
           when List.assoc_opt "ok" fields = Some (`Bool true) ->
             (* only a run that generated code wrote files *)
             let files = out_file :: (if with_tests && target = "ts" then [ tests_file ] else []) in
             let report =
               `Assoc (fields @ [ ("files", `List (List.map (fun f -> `String f) files)) ])
             in
             Ok
               {
                 r with
                 content =
                   [
                     summary ^ "\nWrote: " ^ String.concat ", " files;
                     Yojson.Safe.pretty_to_string report;
                   ];
                 structured = Some report;
               }
         | r -> Ok r))

let gen_tool : Mcp.tool =
  {
    name = "orthos_gen";
    description =
      "Generate the verified, pure core (state and event types and a `step` function) from a spec \
       that lints clean, writing it into out_dir. Call it only after lint has no errors and the \
       human has signed off on the review. Refuses a spec with errors and writes nothing then (see \
       the report's findings). The generated files are not to be edited: write only the shell \
       around the core, never change the core by hand; change the spec and regenerate. The result \
       is the `orthos gen --format json` report plus `files`, the paths written.";
    input_schema = gen_schema;
    call = gen_call;
  }

let verify_tool : Mcp.tool =
  {
    name = "orthos_verify";
    description =
      "Replay an execution trace (ITF JSON, as written by the generated simulator or by the \
       shell's instrumentation) against a spec and report where the real system diverged from it: \
       a state outside the declared ones, an invariant broken, a forbidden command emitted, or a \
       state change no rule explains. Call it after the shell around the generated core exists, to \
       check that the shell really goes through `step`. The result is the `orthos verify --format \
       json` report; each finding carries `trace_states`, the ITF state indices involved. A \
       failing trace means the shell is wrong, not the spec: do not weaken the spec to make it \
       pass.";
    input_schema =
      schema ~required:[ "trace_path" ]
        (spec_properties
        @ [
            ("trace_path", string_property "Path to the trace in ITF JSON format (.itf.json).");
            timeout_property;
          ]);
    call =
      (fun args ->
        to_tool_result
          (let* trace = Result.bind (string_arg args "trace_path") (required "trace_path") in
           let* timeout = timeout_of args in
           if not (Sys.file_exists trace) then
             Error (Printf.sprintf "trace_path %s does not exist" trace)
           else
             with_spec args (fun ~scrub path ->
                 Ok
                   (report_result ~scrub
                      (run_cli ~timeout [ "verify"; "--format"; "json"; "--trace"; trace; path ])))));
  }
