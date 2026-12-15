let protocol_version = "2025-06-18"

type result = { content : string list; structured : Yojson.Safe.t option; is_error : bool }

type tool = {
  name : string;
  description : string;
  input_schema : Yojson.Safe.t;
  call : Yojson.Safe.t -> result;
}

let ok ?structured content = { content; structured; is_error = false }
let failure message = { content = [ message ]; structured = None; is_error = true }
let response = Jsonrpc.response
let error_response = Jsonrpc.error_response

let tool_json (t : tool) =
  `Assoc
    [
      ("name", `String t.name);
      ("description", `String t.description);
      ("inputSchema", t.input_schema);
    ]

let result_json (r : result) =
  `Assoc
    ([
       ( "content",
         `List
           (List.map
              (fun text -> `Assoc [ ("type", `String "text"); ("text", `String text) ])
              r.content) );
       ("isError", `Bool r.is_error);
     ]
    @ match r.structured with Some s -> [ ("structuredContent", s) ] | None -> [])

(* The server answers with its own protocol version whatever the client
   asked for: per the specification the client then decides whether it can
   speak that version or disconnects *)
let initialize ~server_name ~server_version =
  `Assoc
    [
      ("protocolVersion", `String protocol_version);
      ("capabilities", `Assoc [ ("tools", `Assoc [ ("listChanged", `Bool false) ]) ]);
      ("serverInfo", `Assoc [ ("name", `String server_name); ("version", `String server_version) ]);
    ]

let call_tool tools params =
  let open Yojson.Safe.Util in
  match params with
  | `Assoc _ -> (
      match member "name" params with
      | `String name -> (
          match List.find_opt (fun (t : tool) -> t.name = name) tools with
          | None -> Error (Jsonrpc.invalid_params, Printf.sprintf "unknown tool %S" name)
          | Some tool -> (
              match member "arguments" params with
              | (`Assoc _ | `Null) as args -> (
                  let args = if args = `Null then `Assoc [] else args in
                  (* A bug in a tool is reported to the model, not fatal *)
                  match tool.call args with
                  | r -> Ok (result_json r)
                  | exception e ->
                      Ok (result_json (failure ("internal error: " ^ Printexc.to_string e))))
              | _ -> Error (Jsonrpc.invalid_params, "arguments must be an object")))
      | _ -> Error (Jsonrpc.invalid_params, "tools/call needs a string \"name\""))
  | _ -> Error (Jsonrpc.invalid_params, "params must be an object")

let handle ~server_name ~server_version tools message =
  match Jsonrpc.classify message with
  | Notification _ -> None
  | Invalid reply -> Some reply
  | Reply id -> Some (error_response id Jsonrpc.invalid_request "not a JSON-RPC 2.0 request")
  | Request { id; meth; params } -> (
      let respond = function
        | Ok result -> response id result
        | Error (code, msg) -> error_response id code msg
      in
      match meth with
      | "initialize" -> Some (respond (Ok (initialize ~server_name ~server_version)))
      | "ping" -> Some (respond (Ok (`Assoc [])))
      | "tools/list" -> Some (respond (Ok (`Assoc [ ("tools", `List (List.map tool_json tools)) ])))
      | "tools/call" -> Some (respond (call_tool tools params))
      | _ -> Some (error_response id Jsonrpc.method_not_found ("method not found: " ^ meth)))

let handle_line ~server_name ~server_version tools line =
  match Jsonrpc.parse_text line with
  | Error reply -> Some reply
  | Ok message -> (
      try handle ~server_name ~server_version tools message
      with e -> Some (error_response `Null Jsonrpc.internal_error (Printexc.to_string e)))

let serve ~server_name ~server_version tools ic oc =
  let rec loop () =
    match In_channel.input_line ic with
    | None -> ()
    | Some line ->
        (if String.trim line <> "" then
           match handle_line ~server_name ~server_version tools line with
           | Some reply ->
               output_string oc (Yojson.Safe.to_string reply);
               output_char oc '\n';
               flush oc
           | None -> ());
        loop ()
  in
  loop ()
