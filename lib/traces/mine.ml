let assoc_first keys obj = List.find_map (fun k -> List.assoc_opt k obj) keys
let string_field keys obj = match assoc_first keys obj with Some (`String s) -> Some s | _ -> None

let string_list_field keys obj =
  match assoc_first keys obj with
  | Some (`List xs) -> List.filter_map (function `String s -> Some s | _ -> None) xs
  | _ -> []

let assoc_obj keys obj = match assoc_first keys obj with Some (`Assoc kvs) -> kvs | _ -> []
let ty_of_json = function `Int _ -> "Int" | `Bool _ -> "Bool" | _ -> "String"

let ears_lit_of_json = function
  | `Int n -> string_of_int n
  | `Bool b -> string_of_bool b
  | `String s -> Printf.sprintf "%S" s
  | _ -> "0"

type obs_outcome =
  | Obs_trans of { to_state : string; commands : string list }
  | Obs_reject of string

type obs_record = {
  from_state : string;
  event : string;
  outcome : obs_outcome;
  params : (string * Yojson.Safe.t) list;
  before_fields : (string * Yojson.Safe.t) list;
  after_fields : (string * Yojson.Safe.t) list;
}

(* Find a clean Bool or Int threshold guard separating [pos] from [neg] records *)
let find_separator (pos : obs_record list) (neg : obs_record list) : (string * string) option =
  let env_of r = r.params @ r.before_fields in
  let candidate_names =
    match pos with [] -> [] | r :: _ -> List.map fst (env_of r) |> List.sort_uniq String.compare
  in
  let check_var name =
    let vals rs = List.filter_map (fun r -> List.assoc_opt name (env_of r)) rs in
    let pv = vals pos and nv = vals neg in
    if List.length pv <> List.length pos || List.length nv <> List.length neg then None
    else
      match (pv, nv) with
      | `Bool _ :: _, `Bool _ :: _ ->
          let all_true xs = List.for_all (( = ) (`Bool true)) xs in
          let all_false xs = List.for_all (( = ) (`Bool false)) xs in
          if all_true pv && all_false nv then Some (name, "not " ^ name)
          else if all_false pv && all_true nv then Some ("not " ^ name, name)
          else None
      | `Int _ :: _, `Int _ :: _ ->
          let ints xs = List.filter_map (function `Int n -> Some n | _ -> None) xs in
          let pi = ints pv and ni = ints nv in
          if List.length pi <> List.length pv || List.length ni <> List.length nv then None
          else
            let min_p = List.fold_left min max_int pi in
            let max_p = List.fold_left max min_int pi in
            let min_n = List.fold_left min max_int ni in
            let max_n = List.fold_left max min_int ni in
            if max_n < min_p then
              Some (Printf.sprintf "%s > %d" name max_n, Printf.sprintf "%s <= %d" name max_n)
            else if max_p < min_n then
              Some (Printf.sprintf "%s <= %d" name max_p, Printf.sprintf "%s > %d" name max_p)
            else None
      | _ -> None
  in
  List.find_map check_var candidate_names

(* Synthesize field updates from before/after snapshots of a transition group *)
let synthesize_updates (fields : (string * string) list) (recs : obs_record list) :
    (string * string) list =
  List.filter_map
    (fun (fname, fty) ->
      let pairs =
        List.filter_map
          (fun r ->
            match (List.assoc_opt fname r.before_fields, List.assoc_opt fname r.after_fields) with
            | Some b, Some a -> Some (b, a, r.params)
            | _ -> None)
          recs
      in
      if pairs = [] || List.for_all (fun (b, a, _) -> b = a) pairs then None
      else
        (* 1. Constant assignment? *)
        let first_a = match List.hd pairs with _, a, _ -> a in
        if List.for_all (fun (_, a, _) -> a = first_a) pairs then
          Some (fname, ears_lit_of_json first_a)
        else
          (* 2. Parameter assignment? *)
          let param_match =
            match List.hd pairs with
            | _, _, ps ->
                List.find_map
                  (fun (pname, _) ->
                    if List.for_all (fun (_, a, rps) -> List.assoc_opt pname rps = Some a) pairs
                    then Some pname
                    else None)
                  ps
          in
          match param_match with
          | Some p -> Some (fname, p)
          | None ->
              (* 3. Integer delta f + k / f - k? *)
              if fty = "Int" then
                let deltas =
                  List.filter_map
                    (fun (b, a, _) ->
                      match (b, a) with `Int bi, `Int ai -> Some (ai - bi) | _ -> None)
                    pairs
                in
                match deltas with
                | d :: tl when d <> 0 && List.for_all (( = ) d) tl ->
                    if d > 0 then Some (fname, Printf.sprintf "%s + %d" fname d)
                    else Some (fname, Printf.sprintf "%s - %d" fname (-d))
                | _ -> None
              else None)
    fields

type mined = {
  states : string list;
  initial_state : string;
  terminals : string list;
  fields : (string * string) list;
  events : string list;
  commands : string list;
  init_where_clauses : string list;
  by_fe : (string * string, obs_record list) Hashtbl.t;
  fe_order : (string * string) list;  (** most recent first *)
}

(* What the lines of a log say, collected as they are scanned *)
type scan = {
  states_tbl : (string, unit) Hashtbl.t;
  state_order : string list ref;
  init_counts : (string, int) Hashtbl.t;
  seen_entity : (string, unit) Hashtbl.t;
  has_outgoing : (string, unit) Hashtbl.t;
  fields_tbl : (string, string) Hashtbl.t;
  field_order : string list ref;
  events_tbl : (string, (string * string) list) Hashtbl.t;
  event_order : string list ref;
  commands_tbl : (string, unit) Hashtbl.t;
  cmd_order : string list ref;
  obs_records : obs_record list ref;
  init_field_samples : (string, Yojson.Safe.t list) Hashtbl.t;
  all_field_samples : (string, Yojson.Safe.t list) Hashtbl.t;
  parse_err : string option ref;
}

let new_scan () =
  {
    states_tbl = Hashtbl.create 16;
    state_order = ref [];
    init_counts = Hashtbl.create 8;
    seen_entity = Hashtbl.create 32;
    has_outgoing = Hashtbl.create 16;
    fields_tbl = Hashtbl.create 16;
    field_order = ref [];
    events_tbl = Hashtbl.create 16;
    event_order = ref [];
    commands_tbl = Hashtbl.create 16;
    cmd_order = ref [];
    obs_records = ref [];
    init_field_samples = Hashtbl.create 16;
    all_field_samples = Hashtbl.create 16;
    parse_err = ref None;
  }

let add_state { states_tbl; state_order; _ } s =
  if s <> "" && not (Hashtbl.mem states_tbl s) then (
    Hashtbl.add states_tbl s ();
    state_order := s :: !state_order)

let record_fields { fields_tbl; field_order; _ } kvs =
  List.iter
    (fun (k, v) ->
      if k <> "status" && not (Hashtbl.mem fields_tbl k) then (
        Hashtbl.add fields_tbl k (ty_of_json v);
        field_order := k :: !field_order))
    kvs

let add_cmd { commands_tbl; cmd_order; _ } c =
  if c <> "" && not (Hashtbl.mem commands_tbl c) then (
    Hashtbl.add commands_tbl c ();
    cmd_order := c :: !cmd_order)

let add_sample tbl k v =
  let prev = Option.value (Hashtbl.find_opt tbl k) ~default:[] in
  Hashtbl.replace tbl k (v :: prev)

let scan_line sc idx raw_line =
  let {
    seen_entity;
    init_counts;
    has_outgoing;
    events_tbl;
    event_order;
    obs_records;
    init_field_samples;
    all_field_samples;
    parse_err;
    _;
  } =
    sc
  in
  let add_state = add_state sc and record_fields = record_fields sc and add_cmd = add_cmd sc in
  let line = String.trim raw_line in
  if line <> "" && !parse_err = None then
    match Yojson.Safe.from_string line with
    | exception Yojson.Json_error msg ->
        parse_err := Some (Printf.sprintf "line %d: invalid JSON: %s" (idx + 1) msg)
    | `Assoc obj -> (
        let eid =
          Option.value (string_field [ "entity_id"; "orthos.entity"; "id" ] obj) ~default:"default"
        in
        let from_st = string_field [ "from"; "orthos.from" ] obj in
        let to_st = string_field [ "to"; "orthos.to" ] obj in
        let ev = string_field [ "event"; "orthos.event" ] obj in
        let outcome_str =
          Option.value (string_field [ "outcome"; "orthos.outcome" ] obj) ~default:"transitioned"
          |> String.lowercase_ascii
        in
        let cmds = string_list_field [ "commands"; "orthos.commands" ] obj in
        let params = assoc_obj [ "params"; "args"; "payload" ] obj in
        let before_fields = assoc_obj [ "before"; "initial"; "state"; "fields" ] obj in
        let after_fields = assoc_obj [ "after"; "next_state" ] obj in
        record_fields before_fields;
        record_fields after_fields;
        List.iter (fun (k, v) -> add_sample all_field_samples k v) (before_fields @ after_fields);
        Option.iter add_state from_st;
        Option.iter add_state to_st;
        List.iter add_cmd cmds;
        (match from_st with
        | Some s when not (Hashtbl.mem seen_entity eid) ->
            Hashtbl.add seen_entity eid ();
            let c = Option.value (Hashtbl.find_opt init_counts s) ~default:0 in
            Hashtbl.replace init_counts s (c + 1);
            List.iter (fun (k, v) -> add_sample init_field_samples k v) before_fields
        | _ -> ());
        (match ev with
        | Some ev_name ->
            if not (Hashtbl.mem events_tbl ev_name) then (
              Hashtbl.add events_tbl ev_name (List.map (fun (k, v) -> (k, ty_of_json v)) params);
              event_order := ev_name :: !event_order)
        | None -> ());
        match (from_st, ev, to_st) with
        | Some f, Some e, Some t when outcome_str = "transitioned" ->
            Hashtbl.replace has_outgoing f ();
            obs_records :=
              {
                from_state = f;
                event = e;
                outcome = Obs_trans { to_state = t; commands = cmds };
                params;
                before_fields;
                after_fields;
              }
              :: !obs_records
        | Some f, Some e, _ when outcome_str = "rejected" ->
            let reason =
              Option.value
                (string_field [ "reason"; "orthos.reason" ] obj)
                ~default:"rejected in observed trace"
            in
            obs_records :=
              {
                from_state = f;
                event = e;
                outcome = Obs_reject reason;
                params;
                before_fields;
                after_fields;
              }
              :: !obs_records
        | _ -> ())
    | _ -> parse_err := Some (Printf.sprintf "line %d: expected JSON object" (idx + 1))

let summarize sc =
  let {
    states_tbl = _;
    state_order;
    init_counts;
    has_outgoing;
    fields_tbl;
    field_order;
    events_tbl = _;
    event_order;
    cmd_order;
    obs_records;
    init_field_samples;
    _;
  } =
    sc
  in
  let states = List.rev !state_order in
  if states = [] then Error "no states observed in JSONL input (expected `from` / `to` fields)"
  else
    let initial_state =
      fst
        (Hashtbl.fold
           (fun st cnt best -> if cnt > snd best then (st, cnt) else best)
           init_counts
           (List.hd states, -1))
    in
    let terminals =
      List.filter (fun s -> s <> initial_state && not (Hashtbl.mem has_outgoing s)) states
    in
    let fields =
      match List.rev !field_order with
      | [] -> [ ("version_tag", "Int") ]
      | fs -> List.map (fun f -> (f, Hashtbl.find fields_tbl f)) fs
    in
    let events = List.rev !event_order in
    let commands = List.rev !cmd_order in
    let records = List.rev !obs_records in

    (* Synthesize initial `where` clauses for constant initial values *)
    let init_where_clauses =
      List.filter_map
        (fun (fname, fty) ->
          match Hashtbl.find_opt init_field_samples fname with
          | Some (v :: tl) when List.for_all (( = ) v) tl -> (
              match (fty, v) with
              | "Int", `Int n -> Some (Printf.sprintf "%s == %d" fname n)
              | "Bool", `Bool true -> Some fname
              | "Bool", `Bool false -> Some ("not " ^ fname)
              | _ -> None)
          | _ -> if fname = "version_tag" then Some "version_tag == 0" else None)
        fields
    in

    (* Group records by (from_state, event), then partition by outcome *)
    let by_fe = Hashtbl.create 32 in
    let fe_order = ref [] in
    List.iter
      (fun r ->
        let key = (r.from_state, r.event) in
        if not (Hashtbl.mem by_fe key) then fe_order := key :: !fe_order;
        let prev = Option.value (Hashtbl.find_opt by_fe key) ~default:[] in
        Hashtbl.replace by_fe key (r :: prev))
      records;
    Ok
      {
        states;
        initial_state;
        terminals;
        fields;
        events;
        commands;
        init_where_clauses;
        by_fe;
        fe_order = !fe_order;
      }

let emit_declarations buf ~domain sc m =
  let add fmt = Printf.bprintf buf fmt in
  let { states; initial_state; terminals; fields; events; commands; init_where_clauses; _ } = m in
  let events_tbl = sc.events_tbl in
  add "// Draft specification mined from observed traces (MINE-01)\n";
  add "domain %s {\n" domain;
  add "  entity %s {\n" domain;
  List.iteri
    (fun i (f, t) ->
      let sep = if i + 1 = List.length fields then "" else "," in
      add "    %s: %s%s\n" f t sep)
    fields;
  add "  }\n";
  add "  states { %s }\n" (String.concat ", " states);
  (match init_where_clauses with
  | [] -> add "  initial %s\n" initial_state
  | cs -> add "  initial %s where %s\n" initial_state (String.concat " and " cs));
  if terminals <> [] then add "  terminal %s\n" (String.concat ", " terminals);
  add "  events {\n";
  List.iteri
    (fun i ev_name ->
      let ps = Hashtbl.find events_tbl ev_name in
      let sep = if i + 1 = List.length events then "" else "," in
      match ps with
      | [] -> add "    %s%s\n" ev_name sep
      | _ ->
          let pstr = String.concat ", " (List.map (fun (k, t) -> Printf.sprintf "%s: %s" k t) ps) in
          add "    %s(%s)%s\n" ev_name pstr sep)
    events;
  add "  }\n";
  add "  commands { %s }\n" (String.concat ", " commands);
  add "}\n\n"

let emit_invariants buf ~domain sc m ~next_id =
  let add fmt = Printf.bprintf buf fmt in
  let { fields; by_fe; fe_order; _ } = m in
  let all_field_samples = sc.all_field_samples in
  (* Emit ubiquitous numeric invariants when safe (non-negative Int fields that never decrease) *)
  let emitted_inv = ref false in
  List.iter
    (fun (fname, fty) ->
      if fty = "Int" then
        match Hashtbl.find_opt all_field_samples fname with
        | Some xs when xs <> [] && List.for_all (function `Int n -> n >= 0 | _ -> false) xs ->
            (* Only emit f >= 0 if no synthesized rule subtracts from f or assigns a free param *)
            let all_updates =
              List.concat_map
                (fun key -> synthesize_updates fields (Hashtbl.find by_fe key))
                fe_order
            in
            let safe_nonneg =
              List.for_all
                (fun (lhs, rhs) ->
                  lhs <> fname
                  ||
                  match int_of_string_opt rhs with
                  | Some n -> n >= 0
                  | None -> String.length rhs > String.length fname && String.contains rhs '+')
                all_updates
            in
            if safe_nonneg then (
              emitted_inv := true;
              add "[%s] Every %s shall have %s >= 0.\n" (next_id ()) domain fname)
        | _ -> ())
    fields;
  if (not !emitted_inv) && List.mem_assoc "version_tag" fields then
    add "[%s] Every %s shall have version_tag >= 0.\n" (next_id ()) domain

let emit_rules buf sc m ~next_id =
  let add fmt = Printf.bprintf buf fmt in
  let { fields; by_fe; fe_order; _ } = m in
  let events_tbl = sc.events_tbl in
  (* Emit EventDriven rules (with data guards and field updates!) *)
  let emit_rule ~from_st ~ev_pat ~extra_guard ~outcome ~recs =
    let guard =
      match extra_guard with
      | None -> Printf.sprintf "status == %s" from_st
      | Some g -> Printf.sprintf "status == %s and %s" from_st g
    in
    match outcome with
    | Obs_trans { to_state; commands = cmds } ->
        let tgt =
          if to_state = from_st then Printf.sprintf "stay in %s" from_st
          else Printf.sprintf "transition to %s" to_state
        in
        let updates = synthesize_updates fields recs in
        let upd_str =
          match updates with
          | [] -> ""
          | us ->
              " and set "
              ^ String.concat ", " (List.map (fun (f, e) -> Printf.sprintf "%s = %s" f e) us)
        in
        let cmd_str = match cmds with [] -> "" | cs -> " and emit " ^ String.concat ", " cs in
        add "[%s] When %s occurs, if %s, the system shall %s%s%s.\n" (next_id ()) ev_pat guard tgt
          upd_str cmd_str
    | Obs_reject reason ->
        add "[%s] When %s occurs, if %s, the system shall reject with %S.\n" (next_id ()) ev_pat
          guard reason
  in
  List.iter
    (fun (f, e) ->
      let ps = Hashtbl.find events_tbl e in
      let ev_pat =
        match ps with
        | [] -> e
        | _ -> Printf.sprintf "%s(%s)" e (String.concat ", " (List.map fst ps))
      in
      let recs = List.rev (Hashtbl.find by_fe (f, e)) in
      let by_out = Hashtbl.create 4 in
      let out_order = ref [] in
      List.iter
        (fun r ->
          if not (Hashtbl.mem by_out r.outcome) then out_order := r.outcome :: !out_order;
          let prev = Option.value (Hashtbl.find_opt by_out r.outcome) ~default:[] in
          Hashtbl.replace by_out r.outcome (r :: prev))
        recs;
      match List.rev !out_order with
      | [ o ] ->
          emit_rule ~from_st:f ~ev_pat ~extra_guard:None ~outcome:o ~recs:(Hashtbl.find by_out o)
      | [ o1; o2 ] -> (
          let r1 = Hashtbl.find by_out o1 and r2 = Hashtbl.find by_out o2 in
          match find_separator r1 r2 with
          | Some (g1, g2) ->
              emit_rule ~from_st:f ~ev_pat ~extra_guard:(Some g1) ~outcome:o1 ~recs:r1;
              emit_rule ~from_st:f ~ev_pat ~extra_guard:(Some g2) ~outcome:o2 ~recs:r2
          | None -> emit_rule ~from_st:f ~ev_pat ~extra_guard:None ~outcome:o1 ~recs:r1)
      | o1 :: _ ->
          emit_rule ~from_st:f ~ev_pat ~extra_guard:None ~outcome:o1 ~recs:(Hashtbl.find by_out o1)
      | [] -> ())
    (List.rev fe_order)

let ( let* ) = Result.bind

let mine_jsonl ~(domain : string) (content : string) : (string, string) result =
  let sc = new_scan () in
  List.iteri (scan_line sc) (String.split_on_char '\n' content);
  match !(sc.parse_err) with
  | Some msg -> Error msg
  | None ->
      let* m = summarize sc in
      let buf = Buffer.create 2048 in
      let rule_no = ref 0 in
      let next_id () =
        incr rule_no;
        Printf.sprintf "MIN-%02d" !rule_no
      in
      emit_declarations buf ~domain sc m;
      emit_invariants buf ~domain sc m ~next_id;
      emit_rules buf sc m ~next_id;
      Ok (Buffer.contents buf)
