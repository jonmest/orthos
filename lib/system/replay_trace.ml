open Ears
open Ast
module S = System_ast
module P = Product
module T = Traces.Trace

type fields = (string * T.value) list

type state = {
  singletons : (string * fields) list;
  members : (string * (T.value * fields) list) list;
}

type event =
  | System of {
      name : string;
      params : (string * T.value) list;
      per : (string * string * (T.value * T.value) list) list;
    }
  | Own of { comp : string; key : T.value option; name : string; params : (string * T.value) list }

type t = { config : (string * fields) list; initial : state; steps : (event * state) list }
type error = { at : int option; message : string }

let ( let* ) = Result.bind

let map_results f xs =
  List.fold_left
    (fun acc x ->
      let* acc = acc in
      let* y = f x in
      Ok (acc @ [ y ]))
    (Ok []) xs

let fail ?at fmt = Printf.ksprintf (fun message -> Error { at; message }) fmt

(* A member's states are an enum of the product: a state value decodes as
   that enum's value *)
let rec as_product = function
  | T.VState s -> T.VEnum s
  | T.VSet xs -> T.VSet (List.map as_product xs)
  | T.VMap kvs -> T.VMap (List.map (fun (k, v) -> (as_product k, as_product v)) kvs)
  | (T.VInt _ | T.VBool _ | T.VString _ | T.VEnum _) as v -> v

let decode ~at what spec ty json =
  match Traces.Trace_itf.decode_value spec ty json with
  | Ok v -> Ok (as_product v)
  | Error e -> fail ~at "%s: %s" what e

let assoc ~at what = function
  | `Assoc kvs -> Ok kvs
  | `Null -> Ok []
  | _ -> fail ~at "%s is not an object" what

(* --- Members --- *)

(* A member's record: its status and exactly the fields that exist in it *)
let decode_member ~at what (c : P.component) json =
  let spec = c.spec in
  let* kvs = assoc ~at what json in
  let* status =
    match List.assoc_opt state_field kvs with
    | Some j -> (
        match Traces.Trace_itf.decode_value spec (TState spec.domain) j with
        | Ok (T.VState s) when List.mem s spec.states -> Ok s
        | Ok v ->
            fail ~at "%s.%s: %s is not a state of %s" what state_field (T.string_of_value v)
              c.decl.spec_alias
        | Error e -> fail ~at "%s.%s: %s" what state_field e)
    | None -> fail ~at "%s has no %s" what state_field
  in
  let expected =
    List.filter (fun (f, _) -> f <> state_field && field_exists_in spec ~state:status f) spec.fields
  in
  let* () =
    match List.find_opt (fun (f, _) -> f <> state_field && not (List.mem_assoc f expected)) kvs with
    | Some (f, _) ->
        fail ~at "%s has a field %s that %s does not have in %s" what f c.decl.spec_alias status
    | None -> Ok ()
  in
  let* values =
    map_results
      (fun (f, ty) ->
        match List.assoc_opt f kvs with
        | Some j -> decode ~at (what ^ "." ^ f) spec ty j |> Result.map (fun v -> (f, v))
        | None -> fail ~at "%s has no %s, which %s has in %s" what f c.decl.spec_alias status)
      expected
  in
  Ok ((state_field, T.VEnum status) :: values)

let key_ty (c : P.component) =
  match P.key_ty c with
  | Some ty -> ty
  | None -> invalid_arg "Replay_trace.key_ty: only a population has keys"

let decode_key ~at what (c : P.component) k =
  match Traces.Trace_itf.decode_key (key_ty c) k with
  | Ok v -> Ok v
  | Error e -> fail ~at "%s: %s" what e

let decode_state (product : P.t) at json =
  let* kvs = assoc ~at (Printf.sprintf "state #%d" at) json in
  let* () =
    match List.find_opt (fun (k, _) -> k <> "#meta" && Option.is_none (P.find product k)) kvs with
    | Some (k, _) -> fail ~at "%s is not a component of %s" k product.system.name
    | None -> Ok ()
  in
  let singles, pops = List.partition (fun c -> not (P.is_population c)) product.components in
  let* singletons =
    map_results
      (fun (c : P.component) ->
        match List.assoc_opt (P.name c) kvs with
        | Some j ->
            let* fields = decode_member ~at (P.name c) c j in
            Ok (P.name c, fields)
        | None -> fail ~at "state #%d has no %s" at (P.name c))
      singles
  in
  let* members =
    map_results
      (fun (c : P.component) ->
        let* entries =
          assoc ~at (P.name c) (Option.value (List.assoc_opt (P.name c) kvs) ~default:`Null)
        in
        let* ms =
          map_results
            (fun (k, j) ->
              let what = Printf.sprintf "%s[%s]" (P.name c) k in
              let* key = decode_key ~at what c k in
              let* fields = decode_member ~at what c j in
              Ok (key, fields))
            entries
        in
        Ok (P.name c, ms))
      pops
  in
  Ok { singletons; members }

(* --- Events --- *)

(* A key of an object, [`Null] when it is absent or the value is no object *)
let member_of k = function
  | `Assoc kvs -> Option.value (List.assoc_opt k kvs) ~default:`Null
  | _ -> `Null

let decode_params ~at spec (sig_params : (string * ty) list) json =
  let* kvs = assoc ~at "params" json in
  let* () =
    match List.find_opt (fun (p, _) -> not (List.mem_assoc p sig_params)) kvs with
    | Some (p, _) -> fail ~at "the event has no param %s" p
    | None -> Ok ()
  in
  map_results
    (fun (p, ty) ->
      match List.assoc_opt p kvs with
      | Some j -> decode ~at ("param " ^ p) spec ty j |> Result.map (fun v -> (p, v))
      | None -> fail ~at "the event's param %s has no value" p)
    sig_params

(* A system event: a per-member param holds an object, one value per
   member's key *)
let decode_system (product : P.t) ~at (e : S.event) json =
  let declared name = List.exists (fun (p : S.param) -> p.param_name = name) in
  let* given = assoc ~at "params" json in
  let* () =
    match List.find_opt (fun (k, _) -> not (declared k e.ev_params)) given with
    | Some (k, _) -> fail ~at "the event has no param %s" k
    | None -> Ok ()
  in
  let plain = List.filter (fun (p : S.param) -> Option.is_none p.per) e.ev_params in
  let* params =
    decode_params ~at product.base
      (List.map (fun (p : S.param) -> (p.param_name, p.param_ty)) plain)
      (`Assoc (List.filter (fun (k, _) -> declared k plain) given))
  in
  let* per =
    map_results
      (fun (p, pop) ->
        let ty = (List.find (fun (q : S.param) -> q.param_name = p) e.ev_params).param_ty in
        let c = P.component product pop in
        let* entries = assoc ~at ("param " ^ p) (member_of p json) in
        let* values =
          map_results
            (fun (k, j) ->
              let* key = decode_key ~at ("param " ^ p) c k in
              let* v = decode ~at (Printf.sprintf "param %s[%s]" p k) product.base ty j in
              Ok (key, v))
            entries
        in
        Ok (p, pop, values))
      (S.per_params e)
  in
  Ok (System { name = e.ev_name; params; per })

let decode_own (product : P.t) ~at name comp meta =
  match P.find product comp with
  | None -> fail ~at "%s is not a component of %s" comp product.system.name
  | Some c -> (
      match find_signature name (P.own_events product c) with
      | None -> fail ~at "%s is not an event of %s that it handles on its own" name comp
      | Some s ->
          let* key =
            match (P.is_population c, member_of "key" meta) with
            | true, `String k -> decode_key ~at "key" c k |> Result.map Option.some
            | true, `Int n -> decode_key ~at "key" c (string_of_int n) |> Result.map Option.some
            | true, _ -> fail ~at "an event of a member of %s needs its key" comp
            | false, `Null -> Ok None
            | false, _ -> fail ~at "%s is a singleton: its event has no key" comp
          in
          let* params = decode_params ~at c.spec s.sig_params (member_of "params" meta) in
          Ok (Own { comp; key; name; params }))

let decode_event (product : P.t) at meta =
  match (member_of "event" meta, member_of "component" meta) with
  | `String name, `Null -> (
      match S.find_event product.system name with
      | Some e -> decode_system product ~at e (member_of "params" meta)
      | None -> fail ~at "%s is not an event of %s" name product.system.name)
  | `String name, `String comp -> decode_own product ~at name comp meta
  | `String _, _ -> fail ~at "#meta.component is not a string"
  | _ -> fail ~at "state #%d has no #meta.event: the event that led to it" at

(* --- The trace --- *)

let decode_config (product : P.t) json =
  let* kvs = assoc ~at:0 "config" json in
  map_results
    (fun (comp, j) ->
      match P.find product comp with
      | None -> fail "config: %s is not a component of %s" comp product.system.name
      | Some c ->
          let* given = assoc ~at:0 ("config of " ^ comp) j in
          let* values =
            map_results
              (fun (cfg : config_decl) ->
                match List.assoc_opt cfg.config_name given with
                | Some v ->
                    decode ~at:0 ("config " ^ cfg.config_name) c.spec cfg.config_ty v
                    |> Result.map (fun v -> (cfg.config_name, v))
                | None -> fail "config of %s has no %s" comp cfg.config_name)
              c.spec.configs
          in
          Ok (comp, values))
    kvs

let parse (product : P.t) text =
  let* json =
    match Yojson.Basic.from_string text with
    | j -> Ok j
    | exception Yojson.Json_error e -> fail "not JSON: %s" e
  in
  let* states =
    match member_of "states" json with
    | `List (_ :: _ as l) -> Ok l
    | `List [] -> fail "the trace has no states"
    | _ -> fail "the trace has no \"states\" list"
  in
  let* config = decode_config product (member_of "config" json) in
  let* () =
    match
      List.find_opt
        (fun (c : P.component) -> c.spec.configs <> [] && not (List.mem_assoc (P.name c) config))
        product.components
    with
    | Some c -> fail "config has no values for %s" (P.name c)
    | None -> Ok ()
  in
  let* decoded =
    map_results
      (fun (i, j) ->
        let* st = decode_state product i j in
        Ok (i, j, st))
      (List.mapi (fun i j -> (i, j)) states)
  in
  match decoded with
  | [] -> fail "the trace has no states"
  | (_, _, initial) :: rest ->
      let* steps =
        map_results
          (fun (i, j, st) ->
            let* ev = decode_event product i (member_of "#meta" j) in
            Ok (ev, st))
          rest
      in
      Ok { config; initial; steps }
