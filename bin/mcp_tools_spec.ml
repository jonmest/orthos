open Mcp_run
open Mcp_args
open Mcp_summary
open Mcp_schema

let lint_tool : Mcp.tool =
  {
    name = "orthos_lint";
    description =
      "Check an Orthos (EARS state-machine) spec: type errors, contradictory invariants, rules \
       that can never fire, overlapping guards, unhandled inputs (coverage gaps), invariant \
       violations, forbidden emissions, unreachable states and deadlocks, each found with Z3 and \
       bounded model checking. Call it after every edit to a spec, and fix every error before \
       anything else. The result is the report of `orthos lint --format json` (version 1): `ok` is \
       true only with no errors; each finding has a `kind` (call orthos_explain for what it means \
       and how to fix it), the rule IDs involved, a line, a concrete `witness` and, when a path \
       reaches it, a `counterexample` (initial state and steps; for two events whose order \
       matters, `other_order` swaps the last two). `evidence` says per safety rule whether it is \
       `proved` for all reachable states or only `bounded` (model-checked to a depth). A spec with \
       findings is a successful call, not a tool error. spec_path may also name a system file \
       (.system), whose member specs are read next to it: its invariants are proved for any number \
       of members, or broken by a path with one or two members.";
    input_schema = schema (spec_properties @ [ depth_property; timeout_property ]);
    call =
      (fun args ->
        to_tool_result
          (let* depth = int_arg args "depth" in
           let* timeout = timeout_of args in
           with_spec args (fun ~scrub path ->
               let args = depth_args depth @ proof_budget_args ~timeout ~lints:1 in
               Ok
                 (report_result ~scrub
                    (run_cli ~timeout ([ "lint"; "--format"; "json" ] @ args @ [ path ]))))));
  }

let review_tool : Mcp.tool =
  {
    name = "orthos_review";
    description =
      "Produce the review document of a spec, as Markdown: findings, evidence levels, every rule \
       with a solver-found example, the state x event table and the lifecycle diagram. Call it \
       when lint is clean (or when you need to show the remaining findings) and show the document \
       to the human for sign-off before generating code: the human reviews the spec's intent, not \
       generated code. The document is produced even for a spec with errors, which it lists. For a \
       system file (spec_path ending in .system), it is the system review: components, invariants \
       with their evidence, rules by event and what each event does to each component.";
    input_schema = schema (spec_properties @ [ depth_property; timeout_property ]);
    call =
      (fun args ->
        to_tool_result
          (let* depth = int_arg args "depth" in
           let* timeout = timeout_of args in
           with_spec args (fun ~scrub path ->
               let args = depth_args depth @ proof_budget_args ~timeout ~lints:1 in
               match run_cli ~timeout ([ "doc"; "--as"; "review" ] @ args @ [ path ]) with
               | Timed_out ->
                   Ok (Mcp.failure "orthos timed out; raise timeout_seconds or lower depth")
               | Finished { stdout; stderr; _ } ->
                   if String.trim stdout = "" then
                     Ok (Mcp.failure ("orthos produced no review: " ^ String.trim (scrub stderr)))
                   else Ok (Mcp.ok [ scrub stdout ]))));
  }

let explain_tool : Mcp.tool =
  {
    name = "orthos_explain";
    description =
      "Explain a finding kind: what it means and how it is typically fixed. Call it with the \
       `kind` of any finding from orthos_lint, orthos_gen or orthos_verify before you edit the \
       spec in response to it (for example `overlapping-guards`, `coverage-gap`, \
       `invariant-violation`). The guidance says what must never be done to silence the finding, \
       such as deleting or weakening an invariant. An unknown kind returns the list of known \
       kinds.";
    input_schema =
      schema ~required:[ "kind" ]
        [
          ( "kind",
            string_property "A finding kind in kebab-case, as in the `kind` field of a finding." );
        ];
    call =
      (fun args ->
        to_tool_result
          (let* name = Result.bind (string_arg args "kind") (required "kind") in
           match Ears.Finding.kind_of_string name with
           | None ->
               Error
                 (Printf.sprintf "unknown finding kind %S; known kinds: %s" name
                    (String.concat ", "
                       (List.map Ears.Finding.string_of_kind Ears.Finding.all_kinds)))
           | Some kind ->
               let { Ears.Finding.meaning; fix; _ } = Ears.Finding.explanation kind in
               Ok
                 (Mcp.ok
                    ~structured:
                      (`Assoc
                         [
                           ("kind", `String name); ("meaning", `String meaning); ("fix", `String fix);
                         ])
                    [ Printf.sprintf "%s\nMeaning: %s\nTypical fix: %s" name meaning fix ])));
  }

(* The questions shown, one per line, with the answer and what to do *)
let summary_of_questions report =
  let open Yojson.Safe.Util in
  let count k = to_int (member k (member "summary" report)) in
  let head =
    Printf.sprintf "%d question(s), %d answered yes; %d shown, %d decided by the spec, %d recorded."
      (count "questions") (count "yes") (count "shown") (count "decided") (count "recorded")
  in
  let question q =
    let suggested =
      match member "suggested_rule" q with `String r -> "\n  if wrong, add: " ^ r | _ -> ""
    in
    Printf.sprintf "- [%s] %s %s%s"
      (to_string (member "key" q))
      (to_string (member "question" q))
      (to_string (member "answer" q))
      suggested
  in
  let guarantees =
    match to_list (member "guarantees" report) with
    | [] -> []
    | gs -> "Unstated guarantees:" :: List.map (fun g -> "- " ^ to_string (member "rule" g)) gs
  in
  String.concat "\n" ((head :: List.map question (to_list (member "questions" report))) @ guarantees)

let questions_schema =
  schema
    (spec_properties
    @ [
        ( "all",
          `Assoc
            [
              ("type", `String "boolean");
              ("description", `String "Show every question (recorded ones too) and every guarantee.");
            ] );
        ( "after",
          `Assoc
            [
              ("type", `String "array");
              ("items", `Assoc [ ("type", `String "string") ]);
              ( "description",
                `String "States to ask the after-state questions about, as about a terminal state."
              );
            ] );
        ( "accept",
          `Assoc
            [
              ("type", `String "array");
              ("items", `Assoc [ ("type", `String "string") ]);
              ( "description",
                `String
                  "Question keys whose current answer the human confirmed as intended: recorded in \
                   the answers file next to the spec (needs spec_path)." );
            ] );
        depth_property;
        timeout_property;
      ])

let questions_call =
 fun args ->
  to_tool_result
    (let* depth = int_arg args "depth" in
     let* timeout = timeout_of args in
     let* all = bool_arg args "all" in
     let* after = strings_arg args "after" in
     let* accept = strings_arg args "accept" in
     let* path = string_arg args "spec_path" in
     let* () =
       if accept <> [] && path = None then
         Error "accept needs spec_path: answers are recorded next to the spec file"
       else Ok ()
     in
     with_spec args (fun ~scrub path ->
         let args =
           depth_args depth
           @ proof_budget_args ~timeout ~lints:2
           @ (if all = Some true then [ "--all" ] else [])
           @ List.concat_map (fun s -> [ "--after"; s ]) after
           @ List.concat_map (fun k -> [ "--accept"; k ]) accept
         in
         match
           run_cli ~timeout
             ([ "harden"; "--only"; "questions"; "--format"; "json" ] @ args @ [ path ])
         with
         | Timed_out -> Ok (Mcp.failure "orthos timed out; raise timeout_seconds or lower depth")
         | Finished { stdout; stderr; _ } -> (
             match Yojson.Safe.from_string (scrub stdout) with
             | report ->
                 Ok
                   (Mcp.ok ~structured:report
                      [ summary_of_questions report; Yojson.Safe.pretty_to_string report ])
             | exception Yojson.Json_error _ ->
                 Ok (Mcp.failure ("orthos produced no questions: " ^ String.trim (scrub stderr))))))

let questions_tool : Mcp.tool =
  {
    name = "orthos_questions";
    description =
      "Ask what the spec allows without saying so: yes/no questions generated from its structure \
       (after a terminal state, can a command be emitted? can a command be emitted twice for one \
       entity? can a state be entered again, or reached from another? can a field decrease?), each \
       answered with a shortest path (`yes`, with a `counterexample`) or a proof (`no`), the \
       surprising ones first. Each `yes` carries a `suggested_rule`: the temporal rule that \
       forbids the behaviour, ready to paste, which lint will then report broken by the same path. \
       `guarantees` are facts true in every reachable state that no rule states, as invariants \
       ready to paste. Call it when lint is clean, and show the questions to the human: only they \
       know whether a `yes` is intended. Add the suggested rule when they say it is wrong; record \
       the answer with `accept` (the question keys, with spec_path) only when they confirm it is \
       intended. Never accept an answer on your own. The result is the `orthos harden --only \
       questions --format json` document (version 1).";
    input_schema = questions_schema;
    call = questions_call;
  }
