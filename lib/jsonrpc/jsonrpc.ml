let parse_error = -32700
let invalid_request = -32600
let method_not_found = -32601
let invalid_params = -32602
let internal_error = -32603
let response id result = `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ]

let error_response id code message =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", id);
      ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
    ]

let notification meth params =
  `Assoc [ ("jsonrpc", `String "2.0"); ("method", `String meth); ("params", params) ]

type incoming =
  | Request of { id : Yojson.Safe.t; meth : string; params : Yojson.Safe.t }
  | Notification of { meth : string; params : Yojson.Safe.t }
  | Reply of Yojson.Safe.t
  | Invalid of Yojson.Safe.t

let valid_id = function Some (`Int _ | `String _) -> true | _ -> false

let classify = function
  | `Assoc fields -> (
      let id = List.assoc_opt "id" fields in
      let params = Option.value (List.assoc_opt "params" fields) ~default:(`Assoc []) in
      let is_answer = List.mem_assoc "result" fields || List.mem_assoc "error" fields in
      match (List.assoc_opt "jsonrpc" fields, List.assoc_opt "method" fields, id) with
      | Some (`String "2.0"), Some (`String meth), None -> Notification { meth; params }
      | Some (`String "2.0"), Some (`String meth), Some ((`Int _ | `String _) as id) ->
          Request { id; meth; params }
      | Some (`String "2.0"), Some (`String _), Some _ ->
          Invalid (error_response `Null invalid_request "id must be a string or an integer")
      | Some (`String "2.0"), None, Some ((`Int _ | `String _) as id) when is_answer -> Reply id
      | _ ->
          let id = if valid_id id then Option.get id else `Null in
          Invalid (error_response id invalid_request "not a JSON-RPC 2.0 request"))
  | _ ->
      (* batches were removed from MCP and are not used by LSP clients *)
      Invalid (error_response `Null invalid_request "a message must be a JSON object")

let parse_text text =
  match Yojson.Safe.from_string text with
  | exception Yojson.Json_error msg ->
      Error (error_response `Null parse_error ("parse error: " ^ msg))
  | json -> Ok json
