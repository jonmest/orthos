let default_timeout_seconds = 120

let string_arg args name =
  match Yojson.Safe.Util.member name args with
  | `String s -> Ok (Some s)
  | `Null -> Ok None
  | _ -> Error (Printf.sprintf "%s must be a string" name)

let int_arg args name =
  match Yojson.Safe.Util.member name args with
  | `Int n when n >= 0 -> Ok (Some n)
  | `Null -> Ok None
  | _ -> Error (Printf.sprintf "%s must be a non-negative integer" name)

let bool_arg args name =
  match Yojson.Safe.Util.member name args with
  | `Bool b -> Ok (Some b)
  | `Null -> Ok None
  | _ -> Error (Printf.sprintf "%s must be a boolean" name)

let ( let* ) = Cli_util.( let* )

let strings_arg args name =
  match Yojson.Safe.Util.member name args with
  | `Null -> Ok []
  | `List items when List.for_all (function `String _ -> true | _ -> false) items ->
      Ok (List.map Yojson.Safe.Util.to_string items)
  | _ -> Error (Printf.sprintf "%s must be an array of strings" name)

let required name = function Some v -> Ok v | None -> Error (Printf.sprintf "%s is required" name)

(* --- Specs: a path, or inline source written to a temporary file --- *)

let replace_all ~sub ~by s =
  let n = String.length sub in
  let buf = Buffer.create (String.length s) in
  let rec go i =
    if i > String.length s - n then Buffer.add_string buf (String.sub s i (String.length s - i))
    else if String.sub s i n = sub then (
      Buffer.add_string buf by;
      go (i + n))
    else (
      Buffer.add_char buf s.[i];
      go (i + 1))
  in
  if n = 0 then s
  else (
    go 0;
    Buffer.contents buf)

let valid_name name =
  name <> ""
  && String.for_all
       (function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true | _ -> false)
       name

let remove_dir dir =
  Array.iter
    (fun f -> try Sys.remove (Filename.concat dir f) with Sys_error _ -> ())
    (try Sys.readdir dir with Sys_error _ -> [||]);
  try Sys.rmdir dir with Sys_error _ -> ()

(* Run [f] on the spec's path, with [scrub] hiding the temporary directory
   from any text of the output. The spec is given by the arguments
   [<prefix>spec_path] or [<prefix>spec_source] (and [<prefix>name]). *)
let with_spec ?(prefix = "") args f =
  let key name = prefix ^ name in
  let* path = string_arg args (key "spec_path") in
  let* source = string_arg args (key "spec_source") in
  let* name = string_arg args (key "name") in
  match (path, source) with
  | Some _, Some _ ->
      Error (Printf.sprintf "give %s or %s, not both" (key "spec_path") (key "spec_source"))
  | None, None ->
      Error
        (Printf.sprintf "give %s (a file) or %s (the spec text)" (key "spec_path")
           (key "spec_source"))
  | Some path, None -> f ~scrub:Fun.id path
  | None, Some source ->
      let name = Option.value name ~default:(prefix ^ "spec") in
      if not (valid_name name) then Error (key "name" ^ " must be letters, digits, '_' or '-'")
      else
        let dir = Filename.temp_dir "orthos-mcp" "" in
        Fun.protect
          ~finally:(fun () -> remove_dir dir)
          (fun () ->
            let file = Filename.concat dir (name ^ ".orthos") in
            Out_channel.with_open_bin file (fun oc -> output_string oc source);
            f ~scrub:(replace_all ~sub:(dir ^ "/") ~by:"") file)

let rec make_dir dir =
  if Sys.file_exists dir then Ok ()
  else
    let* () = if Filename.dirname dir = dir then Ok () else make_dir (Filename.dirname dir) in
    try Ok (Sys.mkdir dir 0o755) with Sys_error msg -> Error ("cannot create out_dir: " ^ msg)

let timeout_of args =
  let* t = int_arg args "timeout_seconds" in
  Ok (Option.value t ~default:default_timeout_seconds)

(* Unbounded proofs get at most half of the wall-clock limit, shared by the
   [lints] lint runs of the command, so that a short limit ends the run
   with bounded evidence rather than killing it *)
let proof_budget_args ~timeout ~lints =
  let budget = float_of_int timeout /. float_of_int (2 * lints) in
  if budget *. 1000. < float_of_int Lint.Z3_check.default_proof_budget_ms then
    [ "--proof-budget"; Printf.sprintf "%g" budget ]
  else []

let depth_args = function Some d -> [ "--depth"; string_of_int d ] | None -> []
let to_tool_result = function Ok r -> r | Error message -> Mcp.failure message

let require_string args name =
  match string_arg args name with
  | Ok (Some s) -> Ok s
  | Ok None -> Error ("missing required argument: " ^ name)
  | Error e -> Error e
