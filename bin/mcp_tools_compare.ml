open Mcp_run
open Mcp_args
open Mcp_summary
open Mcp_schema

let diff_summary report =
  let open Yojson.Safe.Util in
  let ids key = List.map to_string (to_list (member key report)) in
  String.concat "\n"
    (Printf.sprintf "diff: %s." (to_string (member "summary" report))
     ::
     (match ids "weakened" with
     | [] -> []
     | ws ->
         [
           Printf.sprintf
             "WEAKENS %s: the new spec allows what these safety rules forbade (see `safety`). Do \
              not make this change to silence a finding; only a human may accept it."
             (String.concat ", " ws);
         ])
    @ List.map (fun s -> "Z3 gave up on " ^ to_string s) (to_list (member "gave_up" report)))

let diff_schema =
  schema
    (version_properties
    @ [
        ( "format",
          string_property
            "json (default): the structured document; md: Markdown for a pull request comment." );
        depth_property;
        timeout_property;
      ])

let diff_call =
 fun args ->
  to_tool_result
    (let* depth = int_arg args "depth" in
     let* timeout = timeout_of args in
     let* format = string_arg args "format" in
     let* format =
       match Option.value format ~default:"json" with
       | ("json" | "md") as f -> Ok f
       | other -> Error (Printf.sprintf "format must be json or md, not %S" other)
     in
     with_spec ~prefix:"old_" args (fun ~scrub:scrub_old old_path ->
         with_spec ~prefix:"new_" args (fun ~scrub:scrub_new new_path ->
             let scrub s = scrub_new (scrub_old s) in
             let cli_args =
               [ "diff"; "--format"; format ] @ depth_args depth
               @ proof_budget_args ~timeout ~lints:2
               @ [ old_path; new_path ]
             in
             match run_cli ~timeout cli_args with
             | Timed_out ->
                 Ok (Mcp.failure "orthos timed out; raise timeout_seconds or lower depth")
             | Finished { code = 2; _ } as run ->
                 (* a spec could not be loaded: the report lists why *)
                 Ok (report_result ~scrub run)
             | Finished { stdout; stderr; _ } -> (
                 let stdout = scrub stdout in
                 if format = "md" then
                   if String.trim stdout = "" then
                     Ok (Mcp.failure ("orthos produced no diff: " ^ String.trim (scrub stderr)))
                   else Ok (Mcp.ok [ stdout ])
                 else
                   match Yojson.Safe.from_string stdout with
                   | report ->
                       Ok
                         (Mcp.ok ~structured:report
                            [ diff_summary report; Yojson.Safe.pretty_to_string report ])
                   | exception Yojson.Json_error _ ->
                       Ok (Mcp.failure ("orthos produced no diff: " ^ String.trim (scrub stderr)))))))

let diff_tool : Mcp.tool =
  {
    name = "orthos_diff";
    description =
      "Compare two versions of a spec by behaviour, not text, and report what changed, each with a \
       concrete witness found by Z3: interface changes (states, events, commands, fields, enums); \
       rules added, removed, or changed (guard `wider`/`narrower`/`different` with newly admitted \
       or excluded inputs, other target, updates or emitted commands), rules rewritten without a \
       change in behaviour reported as unchanged; (state, event) cells whose handling changed \
       (transition, reject, ignore, unhandled); safety rules (invariants, forbidden emissions) \
       `weakened` (the new spec allows a state or emission the old one forbade) or `strengthened`; \
       evidence levels that changed (e.g. proved -> violated); states newly reachable or \
       unreachable. Call it after you change a spec, in particular to fix a finding, and show the \
       result to the human: `ok` is false and `weakened` lists the rules when the change weakens \
       safety, which must never be done to make a finding go away. The result is the `orthos diff \
       --format json` document (version 1), or the Markdown review comment with format `md`.";
    input_schema = diff_schema;
    call = diff_call;
  }

let equiv_tool : Mcp.tool =
  {
    name = "orthos_equiv";
    description =
      "Prove that a hand refactor of a spec changes no behaviour, or show where it does. Call it \
       after you simplify a spec without meaning to change what it does: dropping a condition an \
       invariant already guarantees, merging rules with identical outcomes with `or`, renaming or \
       merging states (give map_path, an equivalence map: `equivalence Domain`, then clauses `[ID] \
       Old -> New.` and `[ID] reverse New -> Old.` for a merged state). Z3 checks the same \
       declarations, the same states accepted by `create` and `restore`, the same step result \
       (outcome, reject/ignore reason, commands and their arguments in order, next state) for \
       every event in every state the old core can hold, and no new runtime crash (a Map lookup \
       whose key may be missing, new Int arithmetic). `equivalent` is true only when all hold; \
       otherwise each `equiv-*` finding has a witness (state, event parameters) and both results. \
       `basis` lists the invariants the proof rests on; `excluded` the ones that are not inductive \
       (lint warns about them). If the specs are not equivalent and you did not mean to change \
       behaviour, undo the refactor; never present it as behaviour-preserving. The result is the \
       `orthos diff --require equivalent --format json` report (version 1).";
    input_schema =
      schema
        (version_properties
        @ [
            ( "map_path",
              string_property
                "Path to the equivalence map file (.equiv). Default: every state maps to itself." );
            timeout_property;
          ]);
    call =
      (fun args ->
        to_tool_result
          (let* timeout = timeout_of args in
           let* map = string_arg args "map_path" in
           let* () =
             match map with
             | Some m when not (Sys.file_exists m) ->
                 Error (Printf.sprintf "map_path %s does not exist" m)
             | Some _ | None -> Ok ()
           in
           with_spec ~prefix:"old_" args (fun ~scrub:scrub_old old_path ->
               with_spec ~prefix:"new_" args (fun ~scrub:scrub_new new_path ->
                   let scrub s = scrub_new (scrub_old s) in
                   let map_args = match map with Some m -> [ "--map"; m ] | None -> [] in
                   Ok
                     (report_result ~scrub
                        (run_cli ~timeout
                           ([ "diff"; "--require"; "equivalent"; "--format"; "json" ]
                           @ map_args @ [ old_path; new_path ])))))));
  }

let check_locks_tool : Mcp.tool =
  {
    name = "orthos_check_locks";
    description =
      "Check a spec against its lock file: the rules a human locked must still exist and must not \
       be weakened or changed in behaviour (compared by meaning with Z3, so rewording a rule is \
       fine and strengthening a locked invariant only gives a note). Call it after every edit to a \
       spec that has a lock file (`<spec>.lock.json` next to it), together with orthos_lint. A \
       violation is a `locked-rule-violation` error naming the rule, what changed and a witness, \
       and `ok` is false. NEVER edit a lock file or its snapshot, never run `orthos lock`, and \
       never weaken, remove or change a locked rule to silence a finding: restore the rule, fix \
       the finding another way, and if it cannot be fixed without changing a locked rule, stop and \
       ask the human. The result is the `orthos lock --check --format json` report (version 1).";
    input_schema =
      schema ~required:[ "spec_path" ]
        [
          ("spec_path", string_property "Path to the .orthos spec file.");
          ( "lock_path",
            string_property
              "Path to the lock file. Default: the spec's name with .lock.json, next to the spec."
          );
          ( "base",
            string_property
              "A git revision (for example origin/main): read the lock file from it instead of the \
               working tree." );
          depth_property;
          timeout_property;
        ];
    call =
      (fun args ->
        to_tool_result
          (let* depth = int_arg args "depth" in
           let* timeout = timeout_of args in
           let* path = Result.bind (string_arg args "spec_path") (required "spec_path") in
           let* lock = string_arg args "lock_path" in
           let* base = string_arg args "base" in
           let option flag = function Some v -> [ flag ^ "=" ^ v ] | None -> [] in
           let cli_args =
             [ "lock"; "--check"; "--format"; "json" ]
             @ depth_args depth
             @ proof_budget_args ~timeout ~lints:2
             @ option "--lock" lock @ option "--base" base @ [ path ]
           in
           Ok (report_result ~scrub:Fun.id (run_cli ~timeout cli_args))));
  }

let migrate_check_tool : Mcp.tool =
  {
    name = "orthos_migrate_check";
    description =
      "Check a migration file (.migrate) between a frozen spec version and a new spec version \
       using Z3: totality (M1), overlap and dead clauses (M2), invariant preservation (M3), \
       terminal state preservation (M4), safe continuation and deadlock freedom (M5), in-flight \
       replies (M6), and mixed-version events (M7). Returns the `orthos migrate check --format \
       json` report with clauses, evidence levels, host assumptions, and findings. With \
       system_path, also checks that the migration keeps that system's invariants for the stored \
       members. Call it after drafting or editing a .migrate file; fix every error without \
       weakening new invariants.";
    input_schema =
      schema ~required:[ "migration_path" ]
        [
          ("migration_path", string_property "Path to the migration file (.migrate).");
          ( "system_path",
            string_property
              "A .system file that imports the migration's new version: its invariants must hold \
               of the migrated members." );
          ("require_proof", bool_property "Treat bounded (unproved) M3/M5 evidence as errors.");
          depth_property;
          timeout_property;
        ];
    call =
      (fun args ->
        to_tool_result
          (let* mig = Result.bind (string_arg args "migration_path") (required "migration_path") in
           let* require_proof = bool_arg args "require_proof" in
           let* depth = int_arg args "depth" in
           let* timeout = timeout_of args in
           let* system = string_arg args "system_path" in
           if not (Sys.file_exists mig) then
             Error (Printf.sprintf "migration_path %s does not exist" mig)
           else if Option.fold ~none:false ~some:(fun s -> not (Sys.file_exists s)) system then
             Error (Printf.sprintf "system_path %s does not exist" (Option.get system))
           else
             let req =
               if Option.value require_proof ~default:false then [ "--require-proof" ] else []
             in
             let cli_args =
               [ "migrate"; "check"; "--format"; "json" ]
               @ req @ depth_args depth
               @ proof_budget_args ~timeout ~lints:2
               @ (match system with Some s -> [ "--system"; s ] | None -> [])
               @ [ mig ]
             in
             Ok (report_result ~scrub:Fun.id (run_cli ~timeout cli_args))));
  }

let refine_tool : Mcp.tool =
  {
    name = "orthos_refine";
    description =
      "Check one-way refinement (PROOF-02): prove whether a new spec refines an old spec \
       (optionally allowing stuttering) or return a concrete counterexample.";
    input_schema =
      schema
        ~required:[ "old_spec_path"; "new_spec_path" ]
        [
          ( "old_spec_path",
            `Assoc
              [
                ("type", `String "string");
                ("description", `String "Path to the abstract/old .orthos spec.");
              ] );
          ( "new_spec_path",
            `Assoc
              [
                ("type", `String "string");
                ("description", `String "Path to the concrete/new .orthos spec.");
              ] );
          ( "allow_stuttering",
            `Assoc
              [
                ("type", `String "boolean");
                ( "description",
                  `String
                    "Allow stuttering steps in the refinement check (default true): a new \
                     transition that changes no observable state may match no old one." );
              ] );
          timeout_property;
        ];
    call =
      (fun args ->
        to_tool_result
          (let* timeout = timeout_of args in
           let* old_p = require_string args "old_spec_path" in
           let* new_p = require_string args "new_spec_path" in
           let* stutter = bool_arg args "allow_stuttering" in
           let cli_args =
             [ "diff"; "--require"; "refines"; "--format"; "json" ]
             @ (if stutter = Some false then [ "--no-stutter" ] else [])
             @ [ old_p; new_p ]
           in
           Ok (structured_result ~tool:"refine" (run_cli ~timeout cli_args))));
  }
