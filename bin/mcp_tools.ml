(* The tools of `orthos mcp`. Each runs this same executable as a
   subprocess, so a tool returns exactly what the command prints (the
   `--format json` report, or the review document) and a command's exit
   cannot take the server down. *)

let tools =
  [
    Mcp_tools_spec.lint_tool;
    Mcp_tools_spec.review_tool;
    Mcp_tools_compare.diff_tool;
    Mcp_tools_compare.equiv_tool;
    Mcp_tools_compare.refine_tool;
    Mcp_tools_analyze.simplify_tool;
    Mcp_tools_analyze.mutate_tool;
    Mcp_tools_analyze.report_tool;
    Mcp_tools_spec.questions_tool;
    Mcp_tools_compare.check_locks_tool;
    Mcp_tools_compare.migrate_check_tool;
    Mcp_tools_build.gen_tool;
    Mcp_tools_build.verify_tool;
    Mcp_tools_spec.explain_tool;
  ]

let serve () =
  Mcp.serve ~server_name:"orthos" ~server_version:"0.1.0" tools stdin stdout;
  0
