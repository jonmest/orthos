open Mcp_run

let first_line s = List.hd (String.split_on_char '\n' s)

let finding_line f =
  let open Yojson.Safe.Util in
  let rules =
    match to_list (member "rules" f) with
    | [] -> ""
    | rs -> " " ^ String.concat "," (List.map to_string rs)
  and line = match member "line" f with `Int l -> Printf.sprintf ":%d" l | _ -> "" in
  Printf.sprintf "- %s[%s]%s %s%s: %s"
    (to_string (member "severity" f))
    (to_string (member "kind" f))
    rules
    (to_string (member "file" f))
    line
    (first_line (to_string (member "message" f)))

let summary_of_report report =
  let open Yojson.Safe.Util in
  let count k = to_int (member k (member "summary" report)) in
  let head =
    Printf.sprintf "%s %s: %d error(s), %d warning(s), %d note(s)."
      (to_string (member "command" report))
      (if to_bool (member "ok" report) then "ok" else "FAILED")
      (count "errors") (count "warnings") (count "notes")
  in
  let evidence =
    match member "evidence" report with
    | `List es when es <> [] ->
        [
          "Evidence: "
          ^ String.concat ", "
              (List.map
                 (fun e ->
                   Printf.sprintf "%s %s"
                     (to_string (member "rule" e))
                     (to_string (member "level" e)))
                 es);
        ]
    | _ -> []
  in
  String.concat "\n"
    ((head :: List.map finding_line (to_list (member "findings" report))) @ evidence)

(* The result of a command run with `--format json`: its report. Anything
   else on stdout means the command could not run (bad arguments). *)
let report_result ~scrub = function
  | Timed_out -> Mcp.failure "orthos timed out; raise timeout_seconds or lower depth"
  | Finished { stdout; stderr; _ } -> (
      match Yojson.Safe.from_string (scrub stdout) with
      | report ->
          Mcp.ok ~structured:report
            [ summary_of_report report; Yojson.Safe.pretty_to_string report ]
      | exception Yojson.Json_error _ ->
          Mcp.failure ("orthos produced no report: " ^ String.trim (scrub stderr)))

let structured_result ~tool ?(scrub = Fun.id) = function
  | Timed_out -> Mcp.failure (Printf.sprintf "orthos %s timed out" tool)
  | Finished { stdout; stderr; _ } -> (
      match Yojson.Safe.from_string (scrub stdout) with
      | report -> Mcp.ok ~structured:report [ Yojson.Safe.pretty_to_string report ]
      | exception Yojson.Json_error _ ->
          Mcp.failure (Printf.sprintf "orthos %s failed: %s" tool (String.trim (scrub stderr))))
