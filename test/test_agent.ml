(* What coding agents use: the MCP server driven over stdio, the finding
   explanations, and the skill's spec examples *)

module F = Ears.Finding
module J = Yojson.Safe.Util

let orthos = "../bin/main.exe"
let read_all path = In_channel.with_open_bin path In_channel.input_all

let temp_file ~suffix content =
  let path = Filename.temp_file "orthos_agent" suffix in
  Out_channel.with_open_bin path (fun oc -> output_string oc content);
  path

(* Run orthos with [args] and [stdin]: exit code and stdout *)
let run ?(stdin = "") args =
  let input = temp_file ~suffix:".in" stdin in
  let out = Filename.temp_file "orthos_agent" ".out" in
  let err = Filename.temp_file "orthos_agent" ".err" in
  let code =
    Sys.command (Filename.quote_command orthos ~stdin:input ~stdout:out ~stderr:err args)
  in
  (code, read_all out)

let contains text sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length text && (String.sub text i n = sub || go (i + 1)) in
  go 0

(* --- Explanations --- *)

let test_every_kind_is_explained () =
  List.iter
    (fun kind ->
      let { F.meaning; fix; _ } = F.explanation kind in
      let name = F.string_of_kind kind in
      Alcotest.(check bool) (name ^ " has a meaning") true (String.trim meaning <> "");
      Alcotest.(check bool) (name ^ " has a fix") true (String.trim fix <> "");
      Alcotest.(check bool) (name ^ " is found by its name") true (F.kind_of_string name = Some kind))
    F.all_kinds;
  let names = List.map F.string_of_kind F.all_kinds in
  Alcotest.(check int)
    "no kind is listed twice" (List.length names)
    (List.length (List.sort_uniq String.compare names))

(* The README lists every kind; all_kinds must be that list *)
let test_all_kinds_match_readme () =
  let readme = read_all "../README.md" in
  let marker = "**Kinds:**" in
  let rec find i =
    if String.sub readme i (String.length marker) = marker then i else find (i + 1)
  in
  let start = find 0 in
  let line = String.sub readme start (String.index_from readme start '\n' - start) in
  let documented =
    String.split_on_char '`' line
    |> List.filteri (fun i _ -> i mod 2 = 1)
    |> List.sort String.compare
  in
  Alcotest.(check (list string))
    "kinds" documented
    (List.sort String.compare (List.map F.string_of_kind F.all_kinds))

(* --- The MCP server --- *)

let counter =
  {|domain Counter {
  entity Counter { n: Int }
  states { Open, Done }
  initial Open where n == 0
  events { Inc, Finish }
  commands { Ping }
}

[C-01] Every Counter shall have n >= 0.
[C-02] When Inc occurs,
       if status == Open and n < 3,
       the system shall stay
       and set n = n + 1
       and emit Ping.
[C-03] When Inc occurs,
       if status != Open or n >= 3,
       the system shall reject with "no more increments".
[C-04] When Finish occurs,
       if status == Open,
       the system shall transition to Done.
[C-05] When Finish occurs,
       if status == Done,
       the system shall ignore because "already finished".
|}

let request id meth params =
  Yojson.Safe.to_string
    (`Assoc
       [ ("jsonrpc", `String "2.0"); ("id", `Int id); ("method", `String meth); ("params", params) ])

let call id name arguments =
  request id "tools/call" (`Assoc [ ("name", `String name); ("arguments", arguments) ])

(* The responses to [lines], one per line of output *)
let session lines =
  let code, out = run ~stdin:(String.concat "\n" lines ^ "\n") [ "mcp" ] in
  Alcotest.(check int) "the server ends cleanly when its input does" 0 code;
  String.split_on_char '\n' out
  |> List.filter (fun l -> l <> "")
  |> List.map Yojson.Safe.from_string

let response_with_id id responses =
  match List.find_opt (fun r -> J.member "id" r = `Int id) responses with
  | Some r -> r
  | None -> Alcotest.failf "no response with id %d" id

let tool_result response =
  let result = J.member "result" response in
  Alcotest.(check bool) "not a protocol error" true (J.member "error" response = `Null);
  result

let text_of result =
  J.(result |> member "content" |> to_list |> List.map (fun c -> c |> member "text" |> to_string))

let error_code response = J.(response |> member "error" |> member "code" |> to_int)

let session_responses spec =
  session
    [
      request 1 "initialize"
        (`Assoc
           [
             ("protocolVersion", `String "2025-06-18");
             ("capabilities", `Assoc []);
             ("clientInfo", `Assoc [ ("name", `String "test"); ("version", `String "0") ]);
           ]);
      {|{"jsonrpc":"2.0","method":"notifications/initialized"}|};
      request 2 "ping" (`Assoc []);
      request 3 "tools/list" (`Assoc []);
      call 4 "orthos_lint" (`Assoc [ ("spec_path", `String spec); ("depth", `Int 3) ]);
      call 5 "orthos_lint"
        (`Assoc [ ("spec_source", `String counter); ("name", `String "counter") ]);
      call 6 "orthos_lint"
        (`Assoc [ ("spec_source", `String "domain Broken {"); ("depth", `Int 0) ]);
      call 7 "orthos_explain" (`Assoc [ ("kind", `String "coverage-gap") ]);
      call 8 "orthos_explain" (`Assoc [ ("kind", `String "no-such-kind") ]);
      call 9 "orthos_review" (`Assoc [ ("spec_source", `String counter); ("depth", `Int 2) ]);
    ]

let check_handshake_and_tools responses =
  Alcotest.(check int) "the notification gets no response" 9 (List.length responses);
  let init = tool_result (response_with_id 1 responses) in
  Alcotest.(check string)
    "protocol version" Mcp.protocol_version
    J.(init |> member "protocolVersion" |> to_string);
  Alcotest.(check bool)
    "declares tools" true
    (J.(init |> member "capabilities" |> member "tools") <> `Null);
  ignore (tool_result (response_with_id 2 responses));
  let tools = J.(tool_result (response_with_id 3 responses) |> member "tools" |> to_list) in
  Alcotest.(check (list string))
    "tools"
    [
      "orthos_lint";
      "orthos_review";
      "orthos_diff";
      "orthos_equiv";
      "orthos_refine";
      "orthos_simplify";
      "orthos_mutate";
      "orthos_report";
      "orthos_questions";
      "orthos_check_locks";
      "orthos_migrate_check";
      "orthos_gen";
      "orthos_verify";
      "orthos_explain";
    ]
    (List.map J.(fun t -> t |> member "name" |> to_string) tools);
  List.iter
    (fun t ->
      Alcotest.(check bool)
        "has a description" true
        (String.length J.(t |> member "description" |> to_string) > 100);
      Alcotest.(check string)
        "has an object schema" "object"
        J.(t |> member "inputSchema" |> member "type" |> to_string))
    tools

let check_lint responses spec =
  (* lint of a file, and of the same spec inline, agree with the CLI *)
  let lint = tool_result (response_with_id 4 responses) in
  Alcotest.(check bool) "not a tool error" false J.(lint |> member "isError" |> to_bool);
  let report = J.member "structuredContent" lint in
  Alcotest.(check string) "command" "lint" J.(report |> member "command" |> to_string);
  Alcotest.(check bool) "ok" true J.(report |> member "ok" |> to_bool);
  Alcotest.(check bool)
    "summary text, then the report" true
    (match text_of lint with
    | [ summary; json ] -> String.length summary > 0 && Yojson.Safe.from_string json = report
    | _ -> false);
  let _, cli = run [ "lint"; "--format"; "json"; "--depth"; "3"; spec ] in
  Alcotest.(check bool)
    "the same report as --format json" true
    (Yojson.Safe.from_string cli = report);
  let inline = J.member "structuredContent" (tool_result (response_with_id 5 responses)) in
  Alcotest.(check string)
    "inline source is reported under its name" "counter.orthos"
    J.(inline |> member "file" |> to_string);
  (* a spec that does not parse is a report with a finding, not a failure *)
  let broken = tool_result (response_with_id 6 responses) in
  Alcotest.(check bool) "not a tool error" false J.(broken |> member "isError" |> to_bool);
  let report = J.member "structuredContent" broken in
  Alcotest.(check bool) "not ok" false J.(report |> member "ok" |> to_bool);
  Alcotest.(check string)
    "syntax error" "syntax-error"
    J.(report |> member "findings" |> index 0 |> member "kind" |> to_string)

let check_explain_and_review responses =
  (* explain *)
  let explained = tool_result (response_with_id 7 responses) in
  Alcotest.(check string)
    "explained kind" "coverage-gap"
    J.(explained |> member "structuredContent" |> member "kind" |> to_string);
  let unknown = tool_result (response_with_id 8 responses) in
  Alcotest.(check bool)
    "unknown kind is a tool error" true
    J.(unknown |> member "isError" |> to_bool);
  Alcotest.(check bool)
    "which lists the known kinds" true
    (List.exists (fun t -> contains t "overlapping-guards") (text_of unknown));
  (* review is the document of the CLI *)
  let review = tool_result (response_with_id 9 responses) in
  Alcotest.(check bool)
    "review is Markdown" true
    (match text_of review with [ md ] -> String.length md > 0 && md.[0] = '#' | _ -> false)

let test_session () =
  let spec = temp_file ~suffix:".orthos" counter in
  let responses = session_responses spec in
  check_handshake_and_tools responses;
  check_lint responses spec;
  check_explain_and_review responses

let test_malformed_requests () =
  let responses =
    session
      [
        "this is not json";
        "[1, 2]";
        {|{"jsonrpc":"2.0","id":1}|};
        request 2 "no/such/method" (`Assoc []);
        request 3 "tools/call" (`Assoc [ ("name", `String "no_such_tool") ]);
        request 4 "tools/call" (`Assoc [ ("name", `String "orthos_lint"); ("arguments", `List []) ]);
        call 5 "orthos_lint" (`Assoc []);
        call 6 "orthos_lint" (`Assoc [ ("spec_path", `String "/no/such/file.orthos") ]);
        call 7 "orthos_lint"
          (`Assoc [ ("spec_path", `String "a.orthos"); ("spec_source", `String "x") ]);
        call 8 "orthos_lint"
          (`Assoc [ ("spec_source", `String counter); ("depth", `String "deep") ]);
        call 9 "orthos_gen" (`Assoc [ ("spec_source", `String counter) ]);
        request 10 "ping" (`Assoc []);
      ]
  in
  let codes = List.map (fun r -> try Some (error_code r) with _ -> None) responses in
  Alcotest.(check (list (option int)))
    "error codes in order"
    [ Some (-32700); Some (-32600); Some (-32600); Some (-32601); Some (-32602); Some (-32602) ]
    (List.filteri (fun i _ -> i < 6) codes);
  (* bad arguments are results the model can read, and the server goes on *)
  List.iter
    (fun id ->
      let r = tool_result (response_with_id id responses) in
      Alcotest.(check bool)
        (Printf.sprintf "call %d is a tool error" id)
        true
        J.(r |> member "isError" |> to_bool))
    [ 5; 6; 7; 8; 9 ];
  ignore (tool_result (response_with_id 10 responses))

let test_questions_tool () =
  let spec = temp_file ~suffix:".orthos" counter in
  let answers = Filename.remove_extension spec ^ ".questions.json" in
  let responses =
    session
      [
        call 1 "orthos_questions" (`Assoc [ ("spec_source", `String counter); ("depth", `Int 4) ]);
        call 2 "orthos_questions"
          (`Assoc [ ("spec_source", `String counter); ("accept", `List [ `String "reenter:Open" ]) ]);
        call 3 "orthos_questions"
          (`Assoc [ ("spec_path", `String spec); ("accept", `List [ `String "increase:n" ]) ]);
        call 4 "orthos_questions"
          (`Assoc [ ("spec_path", `String spec); ("after", `String "Done") ]);
      ]
  in
  let first = tool_result (response_with_id 1 responses) in
  Alcotest.(check bool) "not a tool error" false J.(first |> member "isError" |> to_bool);
  let report = J.member "structuredContent" first in
  Alcotest.(check string)
    "the questions document" "questions"
    J.(report |> member "command" |> to_string);
  let keys =
    J.(
      report |> member "questions" |> to_list |> List.map (fun q -> q |> member "key" |> to_string))
  in
  Alcotest.(check bool) "n can increase" true (List.mem "increase:n" keys);
  Alcotest.(check bool)
    "a summary, then the document" true
    (match text_of first with
    | [ summary; _ ] -> contains summary "Can n increase? yes"
    | _ -> false);
  let no_path = tool_result (response_with_id 2 responses) in
  Alcotest.(check bool) "accepting needs a file" true J.(no_path |> member "isError" |> to_bool);
  let accepted = tool_result (response_with_id 3 responses) in
  Alcotest.(check bool) "accepted" false J.(accepted |> member "isError" |> to_bool);
  Alcotest.(check bool) "recorded next to the spec" true (Sys.file_exists answers);
  Alcotest.(check bool)
    "and no longer shown" false
    (List.mem "increase:n"
       J.(
         accepted |> member "structuredContent" |> member "questions" |> to_list
         |> List.map (fun q -> q |> member "key" |> to_string)));
  Alcotest.(check bool)
    "a bad argument is a tool error" true
    J.(tool_result (response_with_id 4 responses) |> member "isError" |> to_bool);
  Sys.remove answers

let test_equiv_tool () =
  let changed =
    Str.replace_first (Str.regexp_string "and emit Ping.") "and emit Ping, Ping." counter
  in
  let responses =
    session
      [
        call 1 "orthos_equiv"
          (`Assoc [ ("old_spec_source", `String counter); ("new_spec_source", `String counter) ]);
        call 2 "orthos_equiv"
          (`Assoc [ ("old_spec_source", `String counter); ("new_spec_source", `String changed) ]);
        call 3 "orthos_equiv"
          (`Assoc
             [
               ("old_spec_source", `String counter);
               ("new_spec_source", `String counter);
               ("map_path", `String "/nonexistent.equiv");
             ]);
      ]
  in
  let report id = J.member "structuredContent" (tool_result (response_with_id id responses)) in
  Alcotest.(check bool)
    "the same spec is equivalent" true
    J.(report 1 |> member "equivalent" |> to_bool);
  Alcotest.(check bool)
    "an extra command is not" false
    J.(report 2 |> member "equivalent" |> to_bool);
  Alcotest.(check bool)
    "a missing map is a tool error" true
    J.(tool_result (response_with_id 3 responses) |> member "isError" |> to_bool)

let test_refine_tool () =
  let old_p = temp_file ~suffix:".orthos" counter in
  (* a new event that stays and emits nothing is a stuttering step *)
  let with_peek =
    Str.replace_first
      (Str.regexp_string "events { Inc, Finish }")
      "events { Inc, Finish, Peek }" counter
    ^ {|[C-06] When Peek occurs,
       if status == Open,
       the system shall stay.
|}
  in
  let new_p = temp_file ~suffix:".orthos" with_peek in
  let refine id stutter =
    call id "orthos_refine"
      (`Assoc
         ([ ("old_spec_path", `String old_p); ("new_spec_path", `String new_p) ]
         @ match stutter with Some b -> [ ("allow_stuttering", `Bool b) ] | None -> []))
  in
  let responses = session [ refine 1 None; refine 2 (Some true); refine 3 (Some false) ] in
  let refines id =
    let result = tool_result (response_with_id id responses) in
    J.(result |> member "structuredContent" |> member "refines" |> to_bool)
  in
  Alcotest.(check bool) "stuttering is allowed by default" true (refines 1);
  Alcotest.(check bool) "when asked for" true (refines 2);
  Alcotest.(check bool) "and refused when disallowed" false (refines 3)

let test_gen_tool () =
  let out_dir = Filename.concat (Filename.temp_dir "orthos_agent" "") "nested/core" in
  let responses =
    session
      [
        call 1 "orthos_gen"
          (`Assoc
             [
               ("spec_source", `String counter);
               ("name", `String "counter");
               ("out_dir", `String out_dir);
               ("with_tests", `Bool true);
             ]);
        call 2 "orthos_gen"
          (`Assoc
             [
               ("spec_source", `String "domain Broken {");
               ("out_dir", `String (Filename.concat out_dir "broken"));
             ]);
      ]
  in
  let report = J.member "structuredContent" (tool_result (response_with_id 1 responses)) in
  let files = J.(report |> member "files" |> to_list |> List.map to_string) in
  Alcotest.(check (list string))
    "files"
    [ Filename.concat out_dir "counter.ts"; Filename.concat out_dir "counter.prop.test.ts" ]
    files;
  List.iter (fun f -> Alcotest.(check bool) (f ^ " exists") true (Sys.file_exists f)) files;
  let refused = J.member "structuredContent" (tool_result (response_with_id 2 responses)) in
  Alcotest.(check bool) "a spec with errors is refused" false J.(refused |> member "ok" |> to_bool);
  Alcotest.(check bool) "and lists no files" true (J.member "files" refused = `Null);
  Alcotest.(check bool)
    "and writes none" false
    (Sys.file_exists (Filename.concat (Filename.concat out_dir "broken") "spec.ts"))

let test_verify_tool () =
  let spec = temp_file ~suffix:".orthos" counter in
  let trace = "../examples/escrow/escrow-trace.itf.json" in
  let escrow = "../examples/escrow/escrow.orthos" in
  let responses =
    session
      [
        call 1 "orthos_verify"
          (`Assoc [ ("spec_path", `String escrow); ("trace_path", `String trace) ]);
        call 2 "orthos_verify"
          (`Assoc [ ("spec_path", `String spec); ("trace_path", `String trace) ]);
        call 3 "orthos_verify" (`Assoc [ ("spec_path", `String spec) ]);
      ]
  in
  let report id = J.member "structuredContent" (tool_result (response_with_id id responses)) in
  Alcotest.(check string) "verify" "verify" J.(report 1 |> member "command" |> to_string);
  Alcotest.(check string) "trace" trace J.(report 1 |> member "trace" |> to_string);
  Alcotest.(check bool) "the escrow trace verifies" true J.(report 1 |> member "ok" |> to_bool);
  Alcotest.(check bool) "another spec's trace does not" false J.(report 2 |> member "ok" |> to_bool);
  Alcotest.(check bool)
    "a trace is required" true
    J.(tool_result (response_with_id 3 responses) |> member "isError" |> to_bool)

(* An agent's "fix" that weakens C-01: the diff says so *)
let test_diff_tool () =
  let weakened =
    let marker = "n >= 0." in
    let i = Test_util.index_of marker counter in
    String.sub counter 0 i ^ "n >= -1."
    ^ String.sub counter
        (i + String.length marker)
        (String.length counter - i - String.length marker)
  in
  let old_path = temp_file ~suffix:".orthos" counter in
  let responses =
    session
      [
        call 1 "orthos_diff"
          (`Assoc [ ("old_spec_path", `String old_path); ("new_spec_source", `String weakened) ]);
        call 2 "orthos_diff"
          (`Assoc
             [
               ("old_spec_source", `String counter);
               ("new_spec_source", `String counter);
               ("format", `String "md");
             ]);
        call 3 "orthos_diff"
          (`Assoc
             [
               ("old_spec_source", `String counter); ("new_spec_source", `String "domain Broken {");
             ]);
        call 4 "orthos_diff" (`Assoc [ ("old_spec_source", `String counter) ]);
      ]
  in
  let result = tool_result (response_with_id 1 responses) in
  Alcotest.(check bool)
    "a weakening is a result, not a tool error" false
    J.(result |> member "isError" |> to_bool);
  let report = J.member "structuredContent" result in
  Alcotest.(check string) "command" "diff" J.(report |> member "command" |> to_string);
  Alcotest.(check bool) "not ok" false J.(report |> member "ok" |> to_bool);
  Alcotest.(check (list string))
    "weakened" [ "C-01" ]
    J.(report |> member "weakened" |> to_list |> List.map to_string);
  Alcotest.(check bool)
    "the summary says so" true
    (match text_of result with summary :: _ -> contains summary "WEAKENS C-01" | [] -> false);
  Alcotest.(check bool)
    "no temporary path leaks" false
    (contains J.(report |> member "new_file" |> to_string) "orthos-mcp");
  (match text_of (tool_result (response_with_id 2 responses)) with
  | [ md ] -> Alcotest.(check bool) "Markdown" true (contains md "# Counter — spec diff")
  | _ -> Alcotest.fail "expected one Markdown document");
  let broken = J.member "structuredContent" (tool_result (response_with_id 3 responses)) in
  Alcotest.(check string)
    "a spec that does not load is reported" "syntax-error"
    J.(broken |> member "findings" |> index 0 |> member "kind" |> to_string);
  Alcotest.(check bool)
    "both versions are required" true
    J.(tool_result (response_with_id 4 responses) |> member "isError" |> to_bool)

(* --- The skill --- *)

let skill_path = "../editors/claude/skills/orthos/SKILL.md"

(* The bodies of the fenced blocks tagged [lang] *)
let fenced_blocks ~lang text =
  let fence = "```" ^ lang in
  let _, _, blocks =
    List.fold_left
      (fun (inside, current, blocks) line ->
        match (inside, String.trim line) with
        | false, l when l = fence -> (true, [], blocks)
        | true, "```" -> (false, [], String.concat "\n" (List.rev current) :: blocks)
        | true, _ -> (true, line :: current, blocks)
        | false, _ -> (false, current, blocks))
      (false, [], []) (String.split_on_char '\n' text)
  in
  List.rev blocks

let test_skill_examples_lint () =
  let blocks = fenced_blocks ~lang:"ears" (read_all skill_path) in
  Alcotest.(check bool) "the skill has spec examples" true (List.length blocks >= 2);
  List.iteri
    (fun i block ->
      let spec = temp_file ~suffix:".orthos" block in
      let code, out = run [ "lint"; "--format"; "json"; spec ] in
      let report = Yojson.Safe.from_string out in
      Alcotest.(check bool)
        (Printf.sprintf "example %d lints without errors (%s)" (i + 1) out)
        true
        (code = 0 && J.(report |> member "ok" |> to_bool)))
    blocks

let test_skill_frontmatter () =
  let text = read_all skill_path in
  Alcotest.(check bool)
    "starts with front matter" true
    (String.length text > 4 && String.sub text 0 4 = "---\n");
  List.iter
    (fun tool -> Alcotest.(check bool) (tool ^ " is mentioned") true (contains text tool))
    [
      "name: orthos";
      "description:";
      "orthos_lint";
      "orthos_review";
      "orthos_diff";
      "orthos_equiv";
      "orthos_refine";
      "orthos_simplify";
      "orthos_mutate";
      "orthos_report";
      "orthos_questions";
      "orthos_check_locks";
      "orthos_gen";
      "orthos_verify";
      "orthos_explain";
    ]

(* lint and review take a system file by path: its members sit next to it *)
let test_system_file () =
  let system = "../examples/refunds/refunds.system" in
  let responses =
    session
      [
        call 1 "orthos_lint" (`Assoc [ ("spec_path", `String system) ]);
        call 2 "orthos_review" (`Assoc [ ("spec_path", `String system) ]);
      ]
  in
  let lint = tool_result (response_with_id 1 responses) in
  let report = J.member "structuredContent" lint in
  Alcotest.(check bool) "ok" true J.(report |> member "ok" |> to_bool);
  Alcotest.(check bool) "evidence" true (J.member "evidence" report <> `Null);
  let review = tool_result (response_with_id 2 responses) in
  Alcotest.(check bool)
    "the system review" true
    (List.exists (Test_util.contains "system review") (text_of review))

(* A migration checked with the system it is a member of *)
let test_migrate_system () =
  let system, migration = System_fixtures.frozen_shop System_fixtures.reopened in
  let responses =
    session
      [
        call 1 "orthos_migrate_check"
          (`Assoc [ ("migration_path", `String migration); ("system_path", `String system) ]);
      ]
  in
  let report = J.member "structuredContent" (tool_result (response_with_id 1 responses)) in
  Alcotest.(check bool) "not ok" false J.(report |> member "ok" |> to_bool);
  Alcotest.(check bool) "the system's evidence" true (J.member "system" report <> `Null)

let () =
  Alcotest.run "orthos agents"
    [
      ( "explanations",
        [
          Alcotest.test_case "every kind is explained" `Quick test_every_kind_is_explained;
          Alcotest.test_case "kinds match the README" `Quick test_all_kinds_match_readme;
        ] );
      ( "mcp",
        [
          Alcotest.test_case "session" `Quick test_session;
          Alcotest.test_case "malformed requests" `Quick test_malformed_requests;
          Alcotest.test_case "questions" `Quick test_questions_tool;
          Alcotest.test_case "a migration with its system" `Quick test_migrate_system;
          Alcotest.test_case "equiv" `Quick test_equiv_tool;
          Alcotest.test_case "refine" `Quick test_refine_tool;
          Alcotest.test_case "gen" `Quick test_gen_tool;
          Alcotest.test_case "verify" `Quick test_verify_tool;
          Alcotest.test_case "diff" `Quick test_diff_tool;
          Alcotest.test_case "a system file" `Quick test_system_file;
        ] );
      ( "skill",
        [
          Alcotest.test_case "examples lint" `Quick test_skill_examples_lint;
          Alcotest.test_case "front matter and tools" `Quick test_skill_frontmatter;
        ] );
    ]
