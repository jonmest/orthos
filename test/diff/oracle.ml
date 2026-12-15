(* Canonical value/step representation, Trace & Z3 oracles, and initial-state
   synthesis for differential testing (TRUST-01). *)

open Ears.Ast
module Trace = Traces.Trace
module Ts = Smt.Transition_system
module Sym = Smt.Symbolic

type state_vals = (string * Trace.value) list
type event_input = { ev_name : string; ev_params : (string * Trace.value) list }

type step_outcome =
  | Transitioned of { rule : string }
  | Rejected of { rule : string; reason : string option }
  | Ignored of { rule : string; reason : string option }
  | Unhandled

type emitted_cmd = { cmd_name : string; cmd_args : Trace.value list }
type step_record = { outcome : step_outcome; state : state_vals; commands : emitted_cmd list }

(* --- Conversions between Trace.value and Ears.Finding.value --- *)

let rec finding_of_trace_value ty (v : Trace.value) : Ears.Finding.value =
  let open Ears.Finding in
  match (ty, v) with
  | TNamed n, _ -> finding_of_trace_value n.named_base v
  | TInt, Trace.VInt n -> Int n
  | TBool, Trace.VBool b -> Bool b
  | TString, Trace.VString s -> String s
  | (TState _ | TRef _), Trace.VState s -> State s
  | TEnum e, Trace.VEnum name -> Enum (e, name)
  | TSet et, Trace.VSet xs -> Set (List.map (finding_of_trace_value et) xs)
  | TMap (kt, vt), Trace.VMap kvs ->
      Map (List.map (fun (k, v) -> (finding_of_trace_value kt k, finding_of_trace_value vt v)) kvs)
  | _ ->
      invalid_arg
        (Printf.sprintf "Oracle.finding_of_trace_value: %s vs %s" (Trace.string_of_value v)
           (string_of_ty ty))

let rec trace_of_finding_value (v : Ears.Finding.value) : Trace.value =
  match v with
  | Ears.Finding.Int n -> Trace.VInt n
  | Ears.Finding.Bool b -> Trace.VBool b
  | Ears.Finding.String s -> Trace.VString s
  | Ears.Finding.State s -> Trace.VState s
  | Ears.Finding.Enum (_, name) -> Trace.VEnum name
  | Ears.Finding.Set xs -> Trace.VSet (List.map trace_of_finding_value xs)
  | Ears.Finding.Map kvs ->
      Trace.VMap (List.map (fun (k, v) -> (trace_of_finding_value k, trace_of_finding_value v)) kvs)
  | Ears.Finding.Opaque s -> invalid_arg ("Oracle.trace_of_finding_value: opaque value " ^ s)

(* The fields a state holds: a payload field only in its states *)
let fields_of (spec : spec) (st : state_vals) =
  match List.assoc_opt state_field st with
  | Some (Trace.VState status) ->
      List.filter (fun (f, _) -> field_exists_in spec ~state:status f) spec.fields
  | Some _ | None -> spec.fields

let canonical_state (spec : spec) (st : state_vals) : state_vals =
  List.map
    (fun (fname, _) ->
      match List.assoc_opt fname st with
      | Some v -> (fname, Trace.canonical v)
      | None -> invalid_arg ("Oracle.canonical_state: missing field " ^ fname))
    (fields_of spec st)

let canonical_record (spec : spec) (r : step_record) : step_record =
  {
    outcome = r.outcome;
    state = canonical_state spec r.state;
    commands =
      List.map (fun c -> { c with cmd_args = List.map Trace.canonical c.cmd_args }) r.commands;
  }

(* --- Comparison --- *)

let outcomes_equal ~check_reason a b =
  match (a, b) with
  | Transitioned { rule = r1 }, Transitioned { rule = r2 } -> r1 = r2
  | Rejected { rule = r1; reason = m1 }, Rejected { rule = r2; reason = m2 } ->
      r1 = r2 && ((not check_reason) || m1 = m2)
  | Ignored { rule = r1; reason = m1 }, Ignored { rule = r2; reason = m2 } ->
      r1 = r2 && ((not check_reason) || m1 = m2)
  | Unhandled, Unhandled -> true
  | (Transitioned _ | Rejected _ | Ignored _ | Unhandled), _ -> false

let states_equal (spec : spec) a b =
  let ca = canonical_state spec a in
  let cb = canonical_state spec b in
  List.length ca = List.length cb
  && List.for_all2 (fun (k1, v1) (k2, v2) -> k1 = k2 && Trace.equal_value v1 v2) ca cb

let cmds_equal a b =
  List.length a = List.length b
  && List.for_all2
       (fun c1 c2 ->
         c1.cmd_name = c2.cmd_name
         && List.length c1.cmd_args = List.length c2.cmd_args
         && List.for_all2 Trace.equal_value c1.cmd_args c2.cmd_args)
       a b

let records_equal ?(check_reason = true) (spec : spec) a b =
  outcomes_equal ~check_reason a.outcome b.outcome
  && states_equal spec a.state b.state && cmds_equal a.commands b.commands

(* --- Pretty-printing --- *)

let string_of_state st =
  "{"
  ^ String.concat ", "
      (List.map (fun (k, v) -> Printf.sprintf "%s=%s" k (Trace.string_of_value v)) st)
  ^ "}"

let string_of_event ev =
  match ev.ev_params with
  | [] -> ev.ev_name ^ "()"
  | ps ->
      Printf.sprintf "%s(%s)" ev.ev_name
        (String.concat ", "
           (List.map (fun (k, v) -> Printf.sprintf "%s=%s" k (Trace.string_of_value v)) ps))

let string_of_outcome = function
  | Transitioned { rule } -> Printf.sprintf "transitioned[%s]" rule
  | Rejected { rule; reason = Some r } -> Printf.sprintf "rejected[%s](%S)" rule r
  | Rejected { rule; reason = None } -> Printf.sprintf "rejected[%s]" rule
  | Ignored { rule; reason = Some r } -> Printf.sprintf "ignored[%s](%S)" rule r
  | Ignored { rule; reason = None } -> Printf.sprintf "ignored[%s]" rule
  | Unhandled -> "unhandled"

let string_of_cmd c =
  match c.cmd_args with
  | [] -> c.cmd_name
  | args ->
      Printf.sprintf "%s(%s)" c.cmd_name (String.concat ", " (List.map Trace.string_of_value args))

let string_of_record r =
  Printf.sprintf "outcome=%s cmds=[%s] state=%s" (string_of_outcome r.outcome)
    (String.concat "; " (List.map string_of_cmd r.commands))
    (string_of_state r.state)

(* --- Trace.eval_step oracle --- *)

let run_trace_eval (spec : spec) ~(initial : state_vals) (events : event_input list) :
    (step_record list, string) result =
  let spec = Ears.Elaborate.spec spec in
  let rec go state acc = function
    | [] -> Ok (List.rev acc)
    | ev :: rest -> (
        match Trace.eval_step spec ~state ~event:ev.ev_name ~params:ev.ev_params with
        | Error err ->
            Error
              (Printf.sprintf "Trace.eval_step error on %s: %s" (string_of_event ev)
                 (Trace.string_of_eval_error err))
        | Ok res ->
            let rec_ =
              match res with
              | Trace.StepTransitioned { rule; state; commands } ->
                  {
                    outcome = Transitioned { rule };
                    state = canonical_state spec state;
                    commands =
                      List.map
                        (fun (c : Trace.emitted_command) ->
                          { cmd_name = c.cmd_name; cmd_args = List.map Trace.canonical c.cmd_args })
                        commands;
                  }
              | Trace.StepRejected { rule; reason; state } ->
                  {
                    outcome = Rejected { rule; reason = Some reason };
                    state = canonical_state spec state;
                    commands = [];
                  }
              | Trace.StepIgnored { rule; reason; state } ->
                  {
                    outcome = Ignored { rule; reason = Some reason };
                    state = canonical_state spec state;
                    commands = [];
                  }
              | Trace.StepUnhandled { state } ->
                  { outcome = Unhandled; state = canonical_state spec state; commands = [] }
            in
            go rec_.state (rec_ :: acc) rest)
  in
  go (canonical_state spec initial) [] events

(* --- ITF JSON export and Trace.verify_trace oracle --- *)

let rec itf_of_value ty (v : Trace.value) : Yojson.Basic.t =
  match (ty, v) with
  | TNamed n, _ -> itf_of_value n.named_base v
  | TInt, Trace.VInt n -> `Assoc [ ("#bigint", `String (string_of_int n)) ]
  | TBool, Trace.VBool b -> `Bool b
  | TString, Trace.VString s -> `String s
  | (TState _ | TRef _), Trace.VState s -> `String s
  | TEnum _, Trace.VEnum s -> `String s
  | TSet et, Trace.VSet xs -> `List (List.map (itf_of_value et) xs)
  | TMap (_, vt), Trace.VMap kvs ->
      let key_str = function
        | Trace.VInt n -> string_of_int n
        | Trace.VBool b -> string_of_bool b
        | Trace.VString s | Trace.VState s | Trace.VEnum s -> s
        | Trace.VSet _ | Trace.VMap _ -> invalid_arg "Oracle.itf_of_value: collection map key"
      in
      `Assoc (List.map (fun (k, v) -> (key_str k, itf_of_value vt v)) kvs)
  | _ ->
      invalid_arg
        (Printf.sprintf "Oracle.itf_of_value: %s vs %s" (Trace.string_of_value v) (string_of_ty ty))

let itf_of_walk (spec : spec) ~(initial : state_vals) (steps : step_record list) : string =
  let state_json idx st emitted =
    let fields_json =
      List.map
        (fun (fname, fty) ->
          let v = List.assoc fname st in
          (fname, itf_of_value fty v))
        (fields_of spec st)
    in
    `Assoc
      [
        ("#meta", `Assoc [ ("index", `Int idx) ]);
        ("current", `Assoc fields_json);
        ("lastEmitted", `List (List.map (fun c -> `String c.cmd_name) emitted));
      ]
  in
  let init_j = state_json 0 initial [] in
  let rest_j = List.mapi (fun i r -> state_json (i + 1) r.state r.commands) steps in
  Yojson.Basic.to_string (`Assoc [ ("states", `List (init_j :: rest_j)) ])

let verify_walk_itf (spec : spec) ~(initial : state_vals) (steps : step_record list) :
    (unit, string) result =
  let json = itf_of_walk spec ~initial steps in
  match Trace.verify_trace spec json with
  | Ok _ -> Ok ()
  | Error vs ->
      Error
        ("orthos verify rejected walk:\n  "
        ^ String.concat "\n  " (List.map Trace.string_of_violation vs))

(* --- Z3 initial state synthesis --- *)

let synthesize_initial_states ?(imported_specs = []) (spec : spec) ~count : state_vals list =
  let spec = Ears.Elaborate.spec spec in
  let sym = Sym.create ~imported_specs spec in
  let ts = Ts.create sym in
  let ctx = Sym.context sym in
  let solver = Z3.Solver.mk_simple_solver ctx in
  let s0 = Sym.fresh_state sym ~tag:"init" in
  Z3.Solver.add solver [ Ts.init ts s0 ];
  (* Keep scalar Ints and Strings small so generated drivers & walks stay readable *)
  let soft_bounds =
    List.filter_map
      (fun (fname, ty) ->
        match Ears.Ast.erase ty with
        | TInt ->
            let z = Sym.field s0 fname in
            Some
              (Z3.Boolean.mk_and ctx
                 [
                   Z3.Arithmetic.mk_ge ctx z (Z3.Arithmetic.Integer.mk_numeral_i ctx (-1000));
                   Z3.Arithmetic.mk_le ctx z (Z3.Arithmetic.Integer.mk_numeral_i ctx 1000);
                 ])
        | TString ->
            let z = Sym.field s0 fname in
            Some
              (Z3.Arithmetic.mk_le ctx (Z3.Seq.mk_seq_length ctx z)
                 (Z3.Arithmetic.Integer.mk_numeral_i ctx 8))
        | _ -> None)
      spec.fields
  in
  let rec loop acc remaining =
    if remaining <= 0 then List.rev acc
    else (
      Z3.Solver.push solver;
      Z3.Solver.add solver soft_bounds;
      let status = Z3.Solver.check solver [] in
      let status =
        if status = Z3.Solver.SATISFIABLE then status
        else (
          Z3.Solver.pop solver 1;
          Z3.Solver.push solver;
          Z3.Solver.check solver [])
      in
      match status with
      | Z3.Solver.SATISFIABLE -> (
          match Z3.Solver.get_model solver with
          | None ->
              Z3.Solver.pop solver 1;
              List.rev acc
          | Some model ->
              let witness = Sym.read_state sym model s0 ~candidates:(fun _ -> []) in
              let st =
                List.map (fun (f, v) -> (f, trace_of_finding_value v)) witness
                |> canonical_state spec
              in
              Z3.Solver.pop solver 1;
              (* Block this exact initial state so the next model differs *)
              Z3.Solver.add solver [ Z3.Boolean.mk_not ctx (Sym.constrain_state sym s0 witness) ];
              loop (st :: acc) (remaining - 1))
      | Z3.Solver.UNSATISFIABLE | Z3.Solver.UNKNOWN ->
          Z3.Solver.pop solver 1;
          List.rev acc)
  in
  loop [] count

(* --- Z3 concrete step oracle (with post-state uniqueness check) --- *)

let eval_bool_model model expr =
  match Z3.Model.eval model expr true with Some v -> Z3.Boolean.is_true v | None -> false

(* The outcome of the first branch that fires in the Z3 [model] *)
let outcome_of_model branches model =
  match List.find_opt (fun (b : Ts.branch) -> eval_bool_model model b.fires) branches with
  | None -> Unhandled
  | Some { rule = None; _ } -> Unhandled
  | Some { rule = Some r; _ } -> (
      match r.kind with
      | EventDriven { outcome = Transition _; _ } -> Transitioned { rule = r.id }
      | EventDriven { outcome = Reject _; _ } -> Rejected { rule = r.id; reason = None }
      | EventDriven { outcome = Ignore _; _ } -> Ignored { rule = r.id; reason = None }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> Unhandled)

(* Z3 equalities pinning every emitted command argument to the expected one,
   after checking the command names and arities *)
let command_arg_equalities (spec : spec) sym ~idx (ev : event_input) fired_emissions
    (exp : step_record) =
  let ctx = Sym.context sym in
  if List.length fired_emissions <> List.length exp.commands then
    Error
      (Printf.sprintf "Z3 step %d (%s): emitted %d command(s) [%s], expected %d [%s]" idx
         (string_of_event ev) (List.length fired_emissions)
         (String.concat ", " (List.map (fun (e : Ts.emission) -> e.command) fired_emissions))
         (List.length exp.commands)
         (String.concat ", " (List.map (fun c -> c.cmd_name) exp.commands)))
  else
    let rec build acc ems cs =
      match (ems, cs) with
      | [], [] -> Ok (List.rev acc)
      | (em : Ts.emission) :: er, (c : emitted_cmd) :: cr ->
          if em.command <> c.cmd_name then
            Error
              (Printf.sprintf "Z3 step %d (%s): command %s != %s" idx (string_of_event ev)
                 em.command c.cmd_name)
          else
            let arg_tys =
              match find_signature em.command spec.commands with
              | Some s -> List.map snd s.sig_params
              | None -> []
            in
            let eqs =
              List.map2
                (fun (ty, z) v ->
                  Z3.Boolean.mk_eq ctx z (Sym.value_expr sym ty (finding_of_trace_value ty v)))
                (List.combine arg_tys em.args) c.cmd_args
            in
            build (List.rev_append eqs acc) er cr
      | [], _ :: _ | _ :: _, [] -> Error "Z3 command length mismatch"
    in
    build [] fired_emissions exp.commands

(* Check that the expected post-state and command arguments are the unique Z3 model *)
let check_unique_post spec sym solver ~s_post ~idx (ev : event_input) ~outcome (exp : step_record)
    cmd_arg_eqs =
  let ctx = Sym.context sym in
  (* Verify that the expected post-state AND all emitted
                         command arguments are the UNIQUE Z3 model *)
  let exp_witness =
    List.map
      (fun (fname, fty) -> (fname, finding_of_trace_value fty (List.assoc fname exp.state)))
      (fields_of spec exp.state)
  in
  let post_and_cmds =
    Z3.Boolean.mk_and ctx (Sym.constrain_state sym s_post exp_witness :: cmd_arg_eqs)
  in
  Z3.Solver.add solver [ Z3.Boolean.mk_not ctx post_and_cmds ];
  match Z3.Solver.check solver [] with
  | Z3.Solver.UNSATISFIABLE ->
      Ok { outcome; state = canonical_state spec exp.state; commands = exp.commands }
  | Z3.Solver.SATISFIABLE ->
      Error
        (Printf.sprintf
           "Z3 step %d (%s): post-state or command args differ from expected or are not unique" idx
           (string_of_event ev))
  | Z3.Solver.UNKNOWN ->
      Error
        (Printf.sprintf "Z3 step %d (%s): uniqueness check UNKNOWN (%s)" idx (string_of_event ev)
           (Z3.Solver.get_reason_unknown solver))

let run_z3_oracle ?(imported_specs = []) (spec : spec) ~(initial : state_vals)
    (events : event_input list) (expected_steps : step_record list) :
    (step_record list, string) result =
  let spec = Ears.Elaborate.spec spec in
  let sym = Sym.create ~imported_specs spec in
  let ts = Ts.create sym in
  let ctx = Sym.context sym in
  let s_pre = Sym.fresh_state sym ~tag:"pre" in
  let s_post = Sym.fresh_state sym ~tag:"post" in
  let step_var = Ts.fresh_step ts ~tag:"ev" in
  let trans_formula = Ts.trans ts s_pre step_var s_post in
  let branches = Ts.branches ts s_pre step_var in
  let emissions = Ts.emissions ts s_pre step_var in
  let solver = Z3.Solver.mk_simple_solver ctx in
  Z3.Solver.add solver [ trans_formula ];
  let rec go idx cur_state acc evs exps =
    match (evs, exps) with
    | [], [] -> Ok (List.rev acc)
    | ev :: ev_rest, exp :: exp_rest -> (
        Z3.Solver.push solver;
        let pre_witness =
          List.map
            (fun (fname, fty) -> (fname, finding_of_trace_value fty (List.assoc fname cur_state)))
            (fields_of spec cur_state)
        in
        let ev_sig =
          match find_signature ev.ev_name spec.events with
          | Some s -> s
          | None -> invalid_arg ("Oracle.run_z3_oracle: unknown event " ^ ev.ev_name)
        in
        let param_eqs =
          let step_ps = Ts.params_of step_var ev.ev_name in
          List.map
            (fun (pname, pty) ->
              let z_param = List.assoc pname step_ps in
              let v = finding_of_trace_value pty (List.assoc pname ev.ev_params) in
              Z3.Boolean.mk_eq ctx z_param (Sym.value_expr sym pty v))
            ev_sig.sig_params
        in
        Z3.Solver.add solver
          (Sym.constrain_state sym s_pre pre_witness
          :: Ts.event_is ts step_var ev.ev_name
          :: param_eqs);
        let result =
          match Z3.Solver.check solver [] with
          | Z3.Solver.UNSATISFIABLE ->
              Error
                (Printf.sprintf "Z3 step %d (%s): UNSAT (no post-state model)" idx
                   (string_of_event ev))
          | Z3.Solver.UNKNOWN ->
              Error
                (Printf.sprintf "Z3 step %d (%s): UNKNOWN (%s)" idx (string_of_event ev)
                   (Z3.Solver.get_reason_unknown solver))
          | Z3.Solver.SATISFIABLE -> (
              match Z3.Solver.get_model solver with
              | None ->
                  Error
                    (Printf.sprintf "Z3 step %d (%s): SAT with no model" idx (string_of_event ev))
              | Some model -> (
                  let outcome = outcome_of_model branches model in
                  let fired_emissions =
                    emissions
                    |> List.filter (fun (em : Ts.emission) -> eval_bool_model model em.emitted)
                    |> List.sort (fun (a : Ts.emission) (b : Ts.emission) ->
                        Int.compare a.position b.position)
                  in
                  (* Check command names & arities, and build Z3 equality
                     assertions for every emitted command argument (handling
                     both scalars and collections like Set/Map). *)
                  let cmd_check = command_arg_equalities spec sym ~idx ev fired_emissions exp in
                  match cmd_check with
                  | Error _ as e -> e
                  | Ok cmd_arg_eqs ->
                      check_unique_post spec sym solver ~s_post ~idx ev ~outcome exp cmd_arg_eqs))
        in
        Z3.Solver.pop solver 1;
        match result with
        | Error _ as e -> e
        | Ok rec_ -> go (idx + 1) rec_.state (rec_ :: acc) ev_rest exp_rest)
    | [], _ :: _ | _ :: _, [] -> Error "Oracle.run_z3_oracle: mismatched event/expected lengths"
  in
  go 0 (canonical_state spec initial) [] events expected_steps
