open Model.Ir
open Ts_names
module L = Layout

(* With no events there is no transition to explore: only the initial
   state is checked, and [randomEvent] (which cannot return) is never
   called. *)
let steps_per_seed (model : model) =
  if rules_by_event model.event_rules = [] then "0" else "options.stepsPerSeed ?? 100"

(* The parameters of a test: the state it starts from, then the model's context *)
let test_params (model : model) =
  List.map
    (fun (name, ty) -> Printf.sprintf "%s: %s" name ty)
    (("initial", state_type model) :: context_params model)

let contract_violation_check =
  L.text
    {|if (res.outcome === "contract-violated") {
  throw new Error(
    `Contract violation ${stringify(res.violation)} at seed=${seed} step=${i}; trace=${stringify(history)}`
  );
}|}

(* One step of the core: deterministic, preserving the invariants and the
   command boundaries, and changing the state only when it transitions *)
let core_step ~(model : model) =
  let ctx = context_arg model in
  L.concat
    [
      L.line "const event = randomEvent(rng, state);";
      L.line "history.push(event);";
      L.linef "const res = step(state, event%s);" ctx;
      L.linef "const res2 = step(state, event%s);" ctx;
      L.text
        {|if (stringify(res) !== stringify(res2)) {
  throw new Error(
    `Non-deterministic step at seed=${seed} step=${i} event=${stringify(event)}`
  );
}|};
      L.when_ (has_fns model) (fun () -> contract_violation_check);
      L.linef "const invErrs = checkInvariants(res.state%s);" ctx;
      L.text
        {|if (invErrs.length > 0) {
  throw new Error(
    `Invariant violation [${invErrs.join(", ")}] at seed=${seed} step=${i}; trace=${stringify(history)}`
  );
}
if (res.outcome !== "transitioned" && stringify(res.state) !== stringify(state)) {
  throw new Error(
    `State changed by a ${res.outcome} step at seed=${seed} step=${i}; trace=${stringify(history)}`
  );
}
const cmdErrs = checkCommandBoundary(state, commandsOf(res));
if (cmdErrs.length > 0) {
  throw new Error(
    `Forbidden command [${cmdErrs.join(", ")}] at seed=${seed} step=${i}; trace=${stringify(history)}`
  );
}
state = res.state;
outcomes[res.outcome]++;
totalTransitions++;|};
    ]

let core_property_tests ~(model : model) =
  let result_type = result_type model in
  L.concat
    [
      L.text
        {|/**
 * Tier 1: Stateful property tests on the locked `step()` core.
 * Verifies invariant preservation, command boundaries, and determinism
 * across `seeds * stepsPerSeed` random event transitions.
 * Start from the state the core's `create` returns.
 */|};
      L.line "export function runCorePropertyTests(";
      L.indent ~by:2
        (Ts_syntax.parameters (test_params model @ [ "options: PropertyTestOptions = {}" ]));
      L.line "): {";
      L.line "  readonly totalTransitions: number;";
      L.linef "  readonly outcomes: Readonly<Record<%s[\"outcome\"], number>>;" result_type;
      L.line "} {";
      L.indent ~by:2
        (L.concat
           [
             L.line "const seeds = options.seeds ?? 50;";
             L.linef "const stepsPerSeed = %s;" (steps_per_seed model);
             L.linef
               "const outcomes = { transitioned: 0, rejected: 0, ignored: 0, unhandled: 0%s };"
               (if has_fns model then ", \"contract-violated\": 0" else "");
             (* The shell's functions meet their contracts on Z3 boundary samples and fuzzed inputs *)
             L.when_ (has_fns model) (fun () -> L.line "verifyFunctions(fns);");
             L.linef "const initViolations = checkInvariants(initial%s);" (context_arg model);
             L.text
               {|if (initViolations.length > 0) {
  throw new Error(
    `Initial state violates invariants: ${initViolations.join(", ")}`
  );
}
let totalTransitions = 0;
for (let seed = 1; seed <= seeds; seed++) {
  const rng = mulberry32(seed);
  let state = initial;|};
             L.indent ~by:2
               (L.concat
                  [
                    L.linef "const history: %s[] = [];" (event_type model);
                    L.line "for (let i = 0; i < stepsPerSeed; i++) {";
                    L.indent ~by:2 (core_step ~model);
                    L.line "}";
                  ]);
             L.line "}";
             L.line "return { totalTransitions, outcomes };";
           ]);
      L.line "}";
      L.blank;
    ]

let adapter ~(model : model) =
  L.concat
    [
      L.linef "export interface %sShellAdapter {" model.domain;
      L.linef "  getState(): %s;" (state_type model);
      L.line "  /** Handles `event` and reports what the core decided. */";
      L.linef "  dispatch(event: %s): %s;" (event_type model) (result_type model);
      L.line "}";
      L.blank;
    ]

let shell_conformance ~(model : model) =
  let adapter_type = model.domain ^ "ShellAdapter" in
  L.concat
    [
      L.text
        {|/**
 * Tier 2: Model-based conformance tests for an imperative shell.
 * Drives both the locked `step()` oracle and the user-provided shell adapter
 * with identical seeded event sequences, asserting zero behavioral drift:
 * the same outcome (rule, reason, commands) and the same resulting state.
 */|};
      L.line "export function verifyShellConformance(";
      L.indent ~by:2
        (Ts_syntax.parameters
           (test_params model
           @ [
               Printf.sprintf "createShell: (initial: %s) => %s" (state_type model) adapter_type;
               "options: PropertyTestOptions = {}";
             ]));
      L.line "): { readonly totalTransitions: number } {";
      L.indent ~by:2
        (L.concat
           [
             L.line "const seeds = options.seeds ?? 50;";
             L.linef "const stepsPerSeed = %s;" (steps_per_seed model);
             L.line "let totalTransitions = 0;";
             L.line "for (let seed = 1; seed <= seeds; seed++) {";
             L.indent ~by:2
               (L.concat
                  [
                    L.line "const rng = mulberry32(seed);";
                    L.line "let oracleState = initial;";
                    L.line "const shell = createShell(initial);";
                    L.linef "const history: %s[] = [];" (event_type model);
                    L.line "for (let i = 0; i < stepsPerSeed; i++) {";
                    L.indent ~by:2
                      (L.concat
                         [
                           L.line "const event = randomEvent(rng, oracleState);";
                           L.line "history.push(event);";
                           L.linef "const expected = step(oracleState, event%s);"
                             (context_arg model);
                           L.text
                             {|const actual = shell.dispatch(event);
if (stringify(actual) !== stringify(expected)) {
  throw new Error(
    `Shell outcome drift at seed=${seed} step=${i}: expected=${stringify(expected)} actual=${stringify(actual)} trace=${stringify(history)}`
  );
}
const actualState = shell.getState();
if (stringify(actualState) !== stringify(expected.state)) {
  throw new Error(
    `Shell state drift at seed=${seed} step=${i}: expected=${stringify(expected.state)} actual=${stringify(actualState)} trace=${stringify(history)}`
  );
}
oracleState = expected.state;
totalTransitions++;|};
                         ]);
                    L.line "}";
                  ]);
             L.line "}";
             L.line "return { totalTransitions };";
           ]);
      L.line "}";
    ]

let section ~(model : model) =
  L.concat
    [
      L.text Runtime.ts_property_test_options;
      L.blank;
      core_property_tests ~model;
      adapter ~model;
      shell_conformance ~model;
    ]
