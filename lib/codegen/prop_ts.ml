open Model.Ir
open Ts_names
module L = Layout

let header (model : model) =
  L.concat
    [
      L.text (Header.line ~style:Slash ~target:"ts-test" model);
      L.line "// Property-based core invariants + imperative shell conformance suite";
      L.linef "// Domain: %s" model.domain;
      L.blank;
    ]

(* The invariants, compiled: the IDs of those a state violates *)
let check_invariants ~mode ~(model : model) =
  let check inv =
    let pred = Ts_expr.emit_expr ~mode ~model ~params:[] inv.inv_predicate in
    let violated =
      match inv.inv_state with
      | None -> Printf.sprintf "!(%s)" pred
      | Some s -> Printf.sprintf "state.tag === %S && !(%s)" s pred
    in
    L.concat
      [
        L.linef "// @satisfies(%s)" inv.inv_rule_id;
        L.linef "if (%s) violations.push(%S);" violated inv.inv_rule_id;
      ]
  in
  let checks = L.concat (List.map check model.invariants) in
  let name = Ts_identifiers.(parameter (read_by checks)) in
  L.concat
    [
      L.line "/** Returns all EARS invariant rule IDs violated by `state`. */";
      L.linef "export function checkInvariants(%s: %s%s): string[] {" (name "state")
        (state_type model) (context_param ~name model);
      L.indent ~by:2
        (L.concat
           [ L.line "const violations: string[] = [];"; checks; L.line "return violations;" ]);
      L.line "}";
      L.blank;
    ]

(* The forbidden emissions, compiled: the IDs of those commands from a state break *)
let check_command_boundary ~(model : model) =
  let check f =
    let forbidden =
      String.concat " || " (List.map (Printf.sprintf "c.tag === %S") f.forbid_commands)
    in
    L.concat
      [
        L.linef "// @satisfies(%s)" f.forbid_rule_id;
        Ts_syntax.block
          (L.linef "if (prevState.tag === %S && commands.some((c) => %s)) {" f.forbid_state
             forbidden)
          (L.linef "violations.push(%S);" f.forbid_rule_id);
      ]
  in
  let checks = L.concat (List.map check model.forbid_emits) in
  let name = Ts_identifiers.(parameter (read_by checks)) in
  L.concat
    [
      L.line
        "/** Returns all EARS forbidden-emission rule IDs violated by `commands` from `prevState`. \
         */";
      L.line "export function checkCommandBoundary(";
      L.linef "  %s: %s," (name "prevState") (state_type model);
      L.linef "  %s: readonly %s[]" (name "commands") (command_type model);
      L.line "): string[] {";
      L.indent ~by:2
        (L.concat
           [ L.line "const violations: string[] = [];"; checks; L.line "return violations;" ]);
      L.line "}";
      L.blank;
    ]

let commands_of ~(model : model) =
  L.concat
    [
      L.linef "function commandsOf(res: %s): readonly %s[] {" (result_type model)
        (command_type model);
      L.line {|  return res.outcome === "transitioned" ? res.commands : [];|};
      L.line "}";
      L.blank;
    ]

let random_event ~mode ~model =
  Ts_random.event_fn ~mode ~model
    {
      function_name = "randomEvent";
      list_name = "candidates";
      random_string = {|["", "acme", "analytics", "billing"][Math.floor(rng() * 4)]|};
      random_number = "Math.floor(rng() * 1000) - 50";
    }

let generate_in_modes ~mode ~core_module (model : model) =
  let tests =
    L.concat
      [
        check_invariants ~mode ~model;
        check_command_boundary ~model;
        L.text Runtime.ts_stringify;
        L.blank;
        commands_of ~model;
        L.text Runtime.ts_mulberry32;
        L.blank;
        random_event ~mode ~model;
        Prop_ts_fns.section ~mode ~model;
        Prop_ts_tests.section ~model;
      ]
  in
  let tests = L.concat [ Ts_core.narrowing ~model tests; tests ] in
  let core = Ts_imports.single_file ~from:core_module model in
  Layout.render (L.concat [ header model; Ts_imports.importing ~mode [ core ] tests ])

let generate ?(core_module = "./core") ?(use_number = false) ?(use_camel = false) (model : model) :
    string =
  generate_in_modes ~mode:(Ts_syntax.mode_of_flags ~use_number ~camel:use_camel) ~core_module model
