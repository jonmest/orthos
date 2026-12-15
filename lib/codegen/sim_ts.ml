open Model.Ir
open Ts_names
module L = Layout

let header (model : model) =
  L.concat
    [
      L.text (Header.line ~style:Slash ~target:"ts-sim" model);
      L.line "// Seeded deterministic simulation harness";
      L.linef "// Domain: %s" model.domain;
      L.blank;
    ]

let has_events (model : model) = rules_by_event model.event_rules <> []

let pick_event ~mode ~model =
  Ts_random.event_fn ~mode ~model
    {
      function_name = "pickEvent";
      list_name = "events";
      random_string = {|rng() > 0.2 ? "acme" : ""|};
      random_number = "Math.floor(rng() * 1000) + 1";
    }

let run_doc =
  L.text
    {|/**
 * A seeded random run of `steps` events from `initial`, as an ITF trace
 * that `orthos verify` replays. Start from the state the core's
 * `create` returns.
 */|}

(* With pure functions, a state records the calls that led to it: the step's,
   and those of the invariants verify checks in it *)
let record_invariants ~model state =
  let config_arg = if has_configs model then ", config" else "" in
  L.when_ (invariants_call_fns model) (fun () ->
      L.linef "invariantErrors(%s%s, recording(fns, calls));" state config_arg)

let steps_loop ~model =
  let config_arg = if has_configs model then ", config" else "" in
  let calls_arg = if has_fns model then ", calls" else "" in
  let step =
    if has_fns model then
      L.concat
        [
          L.line "calls = [];";
          L.linef "const res = step(state, event%s, recording(fns, calls));" config_arg;
        ]
    else L.linef "const res = step(state, event%s);" config_arg
  in
  L.concat
    [
      L.line "const rng = mulberry32(seed);";
      L.line "let state = initial;";
      record_invariants ~model "state";
      L.linef "const states = [toItfState(0, state%s, []%s)];" config_arg calls_arg;
      L.line "for (let i = 1; i <= steps; i++) {";
      L.indent ~by:2
        (L.concat
           [
             L.line "const event = pickEvent(rng, state);";
             step;
             L.line "state = res.state;";
             record_invariants ~model "state";
             L.line {|const commands = res.outcome === "transitioned" ? res.commands : [];|};
             L.linef "states.push(toItfState(i, state%s, commands%s, stepMeta(res)));" config_arg
               calls_arg;
           ]);
      L.line "}";
    ]

(* With no events the trace is the initial state alone; [pickEvent]
   cannot return, so the loop is left out. *)
let initial_only ~model =
  let config_arg = if has_configs model then ", config" else "" in
  let calls_arg = if has_fns model then ", calls" else "" in
  L.concat
    [
      record_invariants ~model "initial";
      L.linef "const states = [toItfState(0, initial%s, []%s)];" config_arg calls_arg;
    ]

let run_simulation ~(model : model) =
  let body =
    L.concat
      [
        L.when_ (has_fns model) (fun () -> L.line "let calls: unknown[] = [];");
        (if has_events model then steps_loop ~model else initial_only ~model);
      ]
  in
  let name = Ts_identifiers.(parameter (read_by body)) in
  let params =
    List.map
      (fun (p, ty) -> Printf.sprintf "%s: %s" (name p) ty)
      (("initial", state_type model) :: context_params model)
    @ [ "seed: number"; Printf.sprintf "%s: number" (name "steps") ]
  in
  let vars =
    [ "\"current\""; "\"lastEmitted\"" ]
    @ (if has_configs model then [ "\"config\"" ] else [])
    @ if has_fns model then [ "\"calls\"" ] else []
  in
  L.concat
    [
      run_doc;
      L.line "export function runSimulation(";
      L.indent ~by:2 (Ts_syntax.parameters params);
      L.line ") {";
      L.indent ~by:2
        (L.concat
           [
             body;
             L.text
               (Printf.sprintf
                  {|return {
  "#meta": {
    format: "ITF",
    source: "%s seeded simulation",
    seed,
  },
  vars: [%s],
  states,
};|}
                  model.domain (String.concat ", " vars));
           ]);
      L.line "}";
    ]

let generate_in_modes ~mode ~core_module (model : model) =
  let simulation =
    L.concat
      [
        L.text ("export " ^ Runtime.ts_mulberry32);
        L.blank;
        L.when_ (has_events model) (fun () -> pick_event ~mode ~model);
        Sim_ts_trace.section ~mode ~model;
        run_simulation ~model;
      ]
  in
  let core = Ts_imports.single_file ~from:core_module model in
  Layout.render (L.concat [ header model; Ts_imports.importing ~mode [ core ] simulation ])

let generate ?(core_module = "./core") ?(use_number = false) ?(use_camel = false) (model : model) :
    string =
  generate_in_modes ~mode:(Ts_syntax.mode_of_flags ~use_number ~camel:use_camel) ~core_module model
