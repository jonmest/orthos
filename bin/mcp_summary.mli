(** Short text summaries of the reports tools return. *)

val report_result : scrub:(string -> string) -> Mcp_run.run -> Mcp.result
(** The result of a command run with [--format json]: its report. Anything else on stdout means the
    command could not run (bad arguments). *)

val structured_result : tool:string -> ?scrub:(string -> string) -> Mcp_run.run -> Mcp.result
(** The report a command printed with [--format json], shown as it is; a timeout or output that is
    not JSON is a failure naming [tool]. *)
