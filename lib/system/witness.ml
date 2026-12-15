open Ears
module S = System_ast
module P = Product

(* Split a product name [c.f] or [c#x] *)
let split_name name =
  let cut i = (String.sub name 0 i, String.sub name (i + 1) (String.length name - i - 1)) in
  match (String.index_opt name '#', String.index_opt name '.') with
  | Some i, _ -> Some (`Ghost, cut i)
  | None, Some i -> Some (`Field, cut i)
  | None, None -> None

(* A component's name in a path: the singleton's, or the member's with its
   key, as [points["E"]], whichever instance of the population it is *)
let instance (product : P.t) (initial : Finding.witness) cname =
  match P.find product cname with
  | Some c when P.is_population c -> (
      match List.assoc_opt (P.key cname) initial with
      | Some k -> Printf.sprintf "%s[%s]" (P.origin c) (Finding.string_of_value k)
      | None -> P.origin c)
  | Some _ | None -> cname

let instances_of (product : P.t) pop =
  List.filter_map
    (fun (c : P.component) -> if P.origin c = pop then Some (P.name c) else None)
    product.components

(* A state of the product as the system's: each existing instance's
   fields, and a field that exists only in some states only there *)
let render_state (product : P.t) ~initial (w : Finding.witness) : Finding.witness =
  let exists cname =
    match P.find product cname with
    | Some c when P.is_population c -> List.assoc_opt (P.present cname) w = Some (Finding.Bool true)
    | Some _ -> true
    | None -> false
  in
  let status cname =
    match List.assoc_opt (P.field cname Ast.state_field) w with
    | Some (Finding.Enum (_, s)) -> Some s
    | Some (Finding.Int _ | Bool _ | String _ | State _ | Set _ | Map _ | Opaque _) | None -> None
  in
  List.filter_map
    (fun (name, v) ->
      match split_name name with
      | Some (`Field, (cname, f)) when exists cname ->
          let c = P.component product cname in
          let here =
            match (Ast.field_scope c.spec f, status cname) with
            | Some states, Some s -> List.mem s states
            | Some _, None | None, _ -> true
          in
          if not here then None
          else
            let v =
              match v with
              | Finding.Enum (_, s) when f = Ast.state_field -> Finding.State s
              | (Finding.Int _ | Bool _ | String _ | State _ | Enum _ | Set _ | Map _ | Opaque _) as
                v ->
                  v
            in
            Some (instance product initial cname ^ "." ^ f, v)
      | Some (`Field, _) | Some (`Ghost, _) | None -> None)
    w

let render_event (product : P.t) ~initial event =
  match split_name event with
  | Some (`Field, (cname, e)) when Option.is_some (P.find product cname) ->
      instance product initial cname ^ "." ^ e
  | Some _ | None -> event

(* A system event's param that holds one value per member of a population is one value per
   instance in the product: as the system's, it is a map from each existing instance's key *)
let render_params (product : P.t) ~initial ~before (s : Finding.step) =
  let present w pop = List.assoc_opt (P.present pop) w = Some (Finding.Bool true) in
  match List.find_opt (fun (e : S.event) -> e.ev_name = s.event) product.system.events with
  | None -> s.params
  | Some ev ->
      let per = S.per_params ev in
      let extra =
        List.concat_map
          (fun (x, pop) ->
            List.filter_map
              (fun inst -> if inst = pop then None else Some (P.instance_param ~pop ~inst x))
              (instances_of product pop))
          per
      in
      List.filter_map
        (fun (name, v) ->
          match List.assoc_opt name per with
          | Some pop ->
              let entries =
                List.filter_map
                  (fun inst ->
                    let value =
                      if inst = pop then Some v
                      else List.assoc_opt (P.instance_param ~pop ~inst name) s.params
                    in
                    match (List.assoc_opt (P.key inst) initial, value) with
                    | Some k, Some v when present before inst || present s.state inst -> Some (k, v)
                    | Some _, Some _ | Some _, None | None, _ -> None)
                  (instances_of product pop)
              in
              Some (name, Finding.Map entries)
          | None -> if List.mem name extra then None else Some (name, v))
        s.params

let rec replace ~from ~into text =
  let n = String.length from in
  let rec find i =
    if i + n > String.length text then None
    else if String.sub text i n = from then Some i
    else find (i + 1)
  in
  match find 0 with
  | None -> text
  | Some i ->
      String.sub text 0 i ^ into
      ^ replace ~from ~into (String.sub text (i + n) (String.length text - i - n))

(* [Generic] numbers a second product rule with the same ID, as [C-10 [2]],
   for the engines; the system has one rule *)
let source_id id =
  match String.rindex_opt id '[' with
  | Some i when i > 0 && id.[i - 1] = ' ' && id.[String.length id - 1] = ']' ->
      String.sub id 0 (i - 1)
  | Some _ | None -> id

(* The rule a step took: in a path with two members of a population, each
   member's rule is named with its key. A label reads [remotes:R-1] for a
   member's own event, [REG-60 (host:H-1, remotes:R-2)] for a system rule *)
let render_outcome (product : P.t) ~initial (outcome : Finding.step_outcome) =
  let two = List.exists (fun (c : P.component) -> Option.is_some c.copy_of) product.components in
  let keyed id (c : P.component) =
    let from = P.name c ^ ":" and into = instance product initial (P.name c) ^ ":" in
    let id =
      if String.starts_with ~prefix:from id then
        into ^ String.sub id (String.length from) (String.length id - String.length from)
      else id
    in
    List.fold_left
      (fun id before -> replace ~from:(before ^ from) ~into:(before ^ into) id)
      id [ "("; ", " ]
  in
  let label id =
    let id = source_id id in
    if two then List.fold_left keyed id (List.filter P.is_population product.components) else id
  in
  match outcome with
  | Transitioned id -> Finding.Transitioned (label id)
  | Rejected id -> Rejected (label id)
  | Ignored id -> Ignored (label id)
  | Unhandled -> Unhandled

let render (product : P.t) (path : Finding.counterexample) : Finding.counterexample =
  let initial = path.initial in
  let _, steps =
    List.fold_left
      (fun (before, acc) (s : Finding.step) ->
        ( s.state,
          {
            s with
            event = render_event product ~initial s.event;
            outcome = render_outcome product ~initial s.outcome;
            params = render_params product ~initial ~before s;
            state = render_state product ~initial s.state;
          }
          :: acc ))
      (initial, []) path.steps
  in
  {
    config = path.config;
    initial = render_state product ~initial path.initial;
    steps = List.rev steps;
  }

(* How many members of each population a path creates *)
let members (product : P.t) (path : Finding.counterexample) =
  let last = match List.rev path.steps with s :: _ -> s.state | [] -> path.initial in
  List.filter_map
    (fun (c : P.component) ->
      if P.is_population c && Option.is_none c.copy_of then
        Some
          ( P.name c,
            List.length
              (List.filter
                 (fun inst -> List.assoc_opt (P.present inst) last = Some (Finding.Bool true))
                 (instances_of product (P.name c))) )
      else None)
    product.components
