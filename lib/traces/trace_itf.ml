open Ears.Ast
open Trace_types

let decode_tag_or_string = function
  | `String s -> Some s
  | `Assoc _ as obj -> Yojson.Basic.Util.(obj |> member "tag" |> to_string_option)
  | _ -> None

let decode_int = function
  | `Int n -> Some n
  | `Assoc _ as obj ->
      Yojson.Basic.Util.(obj |> member "#bigint" |> to_string_option)
      |> Fun.flip Option.bind int_of_string_opt
  | _ -> None

let ( let* ) = Result.bind

(* [f] of every item, or the first error *)
let map_results_s f xs =
  List.fold_left
    (fun acc x ->
      let* acc = acc in
      let* y = f x in
      Ok (acc @ [ y ]))
    (Ok []) xs

(* An enum value: the generated TS writes it as a string ("A"), an ITF
   trace as a tagged constructor qualified by its enum ({"tag": "Slot__A"}) *)
let enum_value_of_constructor ~enum name =
  let prefix = enum ^ "__" in
  if String.starts_with ~prefix name then
    String.sub name (String.length prefix) (String.length name - String.length prefix)
  else name

let decode_enum (spec : spec) e json =
  match decode_tag_or_string json with
  | Some name ->
      let v = enum_value_of_constructor ~enum:e name in
      if List.mem v (enum_values spec e) then Ok (VEnum v)
      else Error (Printf.sprintf "%S is not a value of enum %s" name e)
  | None -> Error (Printf.sprintf "expected a value of enum %s" e)

let rec decode_value (spec : spec) ty json =
  let decode_value = decode_value spec in
  match ty with
  | TEnum e -> decode_enum spec e json
  (* A value of a range type outside its range is no value of the type *)
  | TNamed n -> (
      let* v = decode_value n.named_base json in
      match (v, n.named_range) with
      | VInt i, Some r when not (within r i) ->
          Error (Printf.sprintf "%d is not a %s" i (describe_named n))
      | (VInt _ | VBool _ | VString _ | VState _ | VEnum _ | VSet _ | VMap _), _ -> Ok v)
  | TInt -> (
      match decode_int json with
      | Some n -> Ok (VInt n)
      | None -> (
          match json with
          | `Assoc _ -> Error "Int value outside the 63-bit range orthos verify can replay exactly"
          | _ -> Error "expected Int or {\"#bigint\": \"...\"}"))
  | TBool -> ( match json with `Bool b -> Ok (VBool b) | _ -> Error "expected Bool")
  | TString -> ( match json with `String s -> Ok (VString s) | _ -> Error "expected String")
  (* A sub-machine is abstracted to its status, as in Z3 and the simulator *)
  | TState _ | TRef _ -> (
      match decode_tag_or_string json with
      | Some s -> Ok (VState s)
      | None -> Error "expected State string or {\"tag\": \"...\"}")
  | TSet et ->
      let items =
        match json with
        | `List l -> l
        | `Assoc _ as obj -> (
            match Yojson.Basic.Util.(obj |> member "#set") with `List l -> l | _ -> [])
        | _ -> []
      in
      let rec loop acc = function
        | [] -> Ok (VSet (List.rev acc))
        | x :: xs -> (
            match decode_value et x with Ok v -> loop (v :: acc) xs | Error e -> Error e)
      in
      loop [] items
  (* A total map holds every key; it is kept in declaration order *)
  | TMap (TEnum e, vt) -> (
      let* (kvs : (value * value) list) = decode_value (TMap (TString, vt)) json |> map_entries in
      let keys =
        List.map
          (fun (k, _) ->
            match k with
            | VString s -> s
            | VInt _ | VBool _ | VState _ | VEnum _ | VSet _ | VMap _ -> "")
          kvs
      in
      match List.find_opt (fun v -> not (List.mem v keys)) (enum_values spec e) with
      | Some missing -> Error (Printf.sprintf "the map keyed by %s lacks key %s" e missing)
      | None ->
          let* () =
            match List.find_opt (fun k -> not (List.mem k (enum_values spec e))) keys with
            | Some k -> Error (Printf.sprintf "map key %S is not a value of enum %s" k e)
            | None -> Ok ()
          in
          Ok (VMap (List.map (fun v -> (VEnum v, List.assoc (VString v) kvs)) (enum_values spec e)))
      )
  | TMap (kt, vt) -> (
      match json with
      | `Assoc pairs ->
          let rec loop acc = function
            | [] -> Ok (VMap (List.rev acc))
            | (k, vjson) :: rest -> (
                match (decode_key kt k, decode_value vt vjson) with
                | Ok k, Ok v -> loop ((k, v) :: acc) rest
                | Error e, _ | _, Error e -> Error e)
          in
          loop [] pairs
      | _ -> Ok (VMap []))

(* ITF maps arrive as JSON objects, so every key is a string *)
and decode_key ty key =
  let invalid () = Error (Printf.sprintf "map key %S is not a valid %s" key (string_of_ty ty)) in
  match ty with
  | TNamed n -> decode_key n.named_base key
  | TInt -> ( match int_of_string_opt key with Some n -> Ok (VInt n) | None -> invalid ())
  | TBool -> ( match bool_of_string_opt key with Some b -> Ok (VBool b) | None -> invalid ())
  | TString -> Ok (VString key)
  | TState _ | TRef _ -> Ok (VState key)
  | TEnum _ | TSet _ | TMap _ -> invalid ()

and map_entries = function
  | Ok (VMap kvs) -> Ok kvs
  | Ok (VInt _ | VBool _ | VString _ | VState _ | VEnum _ | VSet _) -> Ok []
  | Error e -> Error e

let decode_emitted json =
  let open Yojson.Basic.Util in
  let items =
    match json with
    | `Null -> []
    | `List l -> l
    | `Assoc _ as obj -> ( match obj |> member "#set" with `List l -> l | _ -> [])
    | _ -> []
  in
  List.filter_map decode_tag_or_string items

(* The pure-function calls recorded in a state's [calls]: each
   [{"fn": name, "args": [...], "result": value}], at the function's
   declared types *)
let decode_calls (spec : spec) state_idx json =
  let open Yojson.Basic.Util in
  let decode_call c =
    match c |> member "fn" with
    | `String fn -> (
        match find_fn fn spec with
        | None ->
            Error
              (Printf.sprintf "State #%d: a call of %s, which the spec does not declare" state_idx
                 fn)
        | Some f ->
            let args = match c |> member "args" with `List l -> l | _ -> [] in
            if List.length args <> List.length f.fn_params then
              Error
                (Printf.sprintf "State #%d: a call of %s with %d arguments; it takes %d" state_idx
                   fn (List.length args) (List.length f.fn_params))
            else
              let* args =
                map_results_s
                  (fun ((_, ty), a) -> decode_value spec ty a)
                  (List.combine f.fn_params args)
              in
              let* result = decode_value spec f.fn_result (c |> member "result") in
              Ok { fn; args; result })
    | _ -> Error (Printf.sprintf "State #%d: a call without its \"fn\"" state_idx)
  in
  match json with
  | `Null -> Ok []
  | `List calls ->
      Result.map_error
        (fun msg -> Printf.sprintf "State #%d call: %s" state_idx msg)
        (map_results_s decode_call calls)
  | _ -> Error (Printf.sprintf "State #%d: \"calls\" is not a list" state_idx)

let decode_state_json (spec : spec) idx st : (trace_state, string) result =
  let open Yojson.Basic.Util in
  let state_idx =
    match st |> member "#meta" with
    | `Assoc _ as m -> (
        match m |> member "index" |> to_int_option with Some i -> i | None -> idx)
    | _ -> idx
  in
  let current_obj = match st |> member "current" with `Assoc _ as c -> c | _ -> st in
  let rec decode_fields f_acc = function
    | [] -> Ok (List.rev f_acc)
    | (fname, fty) :: fs -> (
        let v_json = current_obj |> member fname in
        match decode_value spec fty v_json with
        | Ok v -> decode_fields ((fname, v) :: f_acc) fs
        | Error msg -> Error (Printf.sprintf "State #%d field %S: %s" state_idx fname msg))
  in
  (* A payload field is part of the state only in its states. Elsewhere
     the trace may leave it out, or hold the stale value of a flat record
     (an ITF run), and it is not read. *)
  let in_status =
    let status_field = find_state_field_name spec in
    match decode_value spec (TState spec.domain) (current_obj |> member status_field) with
    | Ok (VState status) -> fun f -> field_exists_in spec ~state:status f
    | Ok (VInt _ | VBool _ | VString _ | VEnum _ | VSet _ | VMap _) | Error _ ->
        fun f -> not (is_payload_field spec f)
  in
  (* The configuration values are a variable of their own, [config]: the
     same in every state, which a step that changes them cannot explain *)
  let decode_configs () =
    let config_obj = st |> member "config" in
    List.fold_left
      (fun acc c ->
        let* acc = acc in
        match config_obj |> member c.config_name with
        | `Null ->
            Error
              (Printf.sprintf "State #%d: configuration value %S is missing from its \"config\""
                 state_idx c.config_name)
        | json -> (
            match decode_value spec c.config_ty json with
            | Ok v -> Ok (acc @ [ (c.config_name, v) ])
            | Error msg ->
                Error
                  (Printf.sprintf "State #%d configuration value %S: %s" state_idx c.config_name msg)
            ))
      (Ok []) spec.configs
  in
  match decode_fields [] (List.filter (fun (f, _) -> in_status f) spec.fields) with
  | Error e -> Error e
  | Ok fields ->
      let* configs = decode_configs () in
      let emitted = decode_emitted (st |> member "lastEmitted") in
      let* calls = decode_calls spec state_idx (st |> member "calls") in
      Ok { index = state_idx; fields = fields @ configs; emitted; calls }

let parse_itf_states (spec : spec) (json_str : string) : (trace_state list, string) result =
  let open Yojson.Basic.Util in
  try
    let root = Yojson.Basic.from_string json_str in
    let states_json = root |> member "states" |> to_list in
    let rec parse_all idx acc = function
      | [] -> Ok (List.rev acc)
      | st :: rest -> (
          match decode_state_json spec idx st with
          | Error e -> Error e
          | Ok s -> parse_all (idx + 1) (s :: acc) rest)
    in
    parse_all 0 [] states_json
  with
  | Yojson.Json_error msg -> Error ("Invalid JSON: " ^ msg)
  | Type_error (msg, _) -> Error ("ITF schema error: " ^ msg)
