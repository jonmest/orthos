open Ears.Ast

let rec decode_value (ty : ty) (j : Yojson.Safe.t) : Trace.value option =
  match (ty, j) with
  | TInt, `Int n -> Some (Trace.VInt n)
  | TBool, `Bool b -> Some (Trace.VBool b)
  | TString, `String s -> Some (Trace.VString s)
  | TState _, `String s | TRef _, `String s -> Some (Trace.VState s)
  | TEnum _, `String s -> Some (Trace.VEnum s)
  | TNamed n, v -> decode_value n.named_base v
  | TSet et, `List xs ->
      let ds = List.filter_map (decode_value et) xs in
      if List.length ds = List.length xs then Some (Trace.VSet ds) else None
  | TMap (kt, vt), `Assoc kvs ->
      let ds =
        List.filter_map
          (fun (k, v) ->
            match (decode_value kt (`String k), decode_value vt v) with
            | Some dk, Some dv -> Some (dk, dv)
            | _ -> None)
          kvs
      in
      Some (Trace.VMap ds)
  | (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TSet _ | TMap _), _ -> None

let default_value (spec : spec) (ty : ty) : Trace.value =
  match ty with
  | TInt -> Trace.VInt 0
  | TBool -> Trace.VBool false
  | TString -> Trace.VString ""
  | TState _ -> Trace.VState spec.initial.init_state
  | TRef _ -> Trace.VState ""
  | TEnum name -> (
      match List.find_opt (fun e -> e.enum_name = name) spec.enums with
      | Some { enum_values = first :: _; _ } -> Trace.VEnum first
      | Some { enum_values = []; _ } ->
          invalid_arg "Event_decode.default_value: an enum without values (the parser requires one)"
      | None -> Trace.VEnum "")
  | TNamed n -> (
      match n.named_base with
      | TInt -> Trace.VInt (match n.named_range with Some { lo = Some l; _ } -> l | _ -> 0)
      | TString -> Trace.VString ""
      | TBool | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _ -> Trace.VInt 0)
  | TSet _ -> Trace.VSet []
  | TMap _ -> Trace.VMap []

let assoc_first keys obj = List.find_map (fun k -> List.assoc_opt k obj) keys
let string_field keys obj = match assoc_first keys obj with Some (`String s) -> Some s | _ -> None
let int_field keys obj = match assoc_first keys obj with Some (`Int n) -> Some n | _ -> None

let string_list_field keys obj =
  match assoc_first keys obj with
  | Some (`List xs) -> Some (List.filter_map (function `String s -> Some s | _ -> None) xs)
  | _ -> None

let waiting_states_of (spec : spec) : string list =
  let reply_cmds = List.map (fun (r : reply_decl) -> r.request) spec.replies in
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | EventDriven { outcome = Transition { target = Goto st; commands; _ }; _ }
        when List.exists (fun (c : command_emit) -> List.mem c.cmd_name reply_cmds) commands ->
          Some st
      | EventDriven { outcome = Transition { target = Goto _ | Stay; _ }; _ }
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          None)
    spec.rules
  |> List.sort_uniq String.compare

let status_of_state (st : (string * Trace.value) list) =
  match List.assoc_opt state_field st with
  | Some (Trace.VState s) -> s
  | Some (VInt _ | VBool _ | VString _ | VEnum _ | VSet _ | VMap _) | None -> ""

let initial_state (spec : spec) obj =
  let init_obj =
    match assoc_first [ "initial"; "initial_state" ] obj with Some (`Assoc kvs) -> kvs | _ -> []
  in
  List.map
    (fun (fname, fty) ->
      if fname = state_field then
        match string_field [ "from"; "orthos.from"; "status" ] init_obj with
        | Some s -> (fname, Trace.VState s)
        | None -> (fname, Trace.VState spec.initial.init_state)
      else
        match Option.bind (List.assoc_opt fname init_obj) (decode_value fty) with
        | Some v -> (fname, v)
        | None -> (fname, default_value spec fty))
    spec.fields

let params (spec : spec) ev_name obj =
  let param_obj =
    match assoc_first [ "params"; "args"; "payload" ] obj with Some (`Assoc kvs) -> kvs | _ -> []
  in
  match List.find_opt (fun (s : signature) -> s.sig_name = ev_name) spec.events with
  | None -> []
  | Some ev_sig ->
      List.filter_map
        (fun (pname, pty) ->
          match List.assoc_opt pname param_obj with
          | Some j -> Option.map (fun v -> (pname, v)) (decode_value pty j)
          | None -> Some (pname, default_value spec pty))
        ev_sig.sig_params
