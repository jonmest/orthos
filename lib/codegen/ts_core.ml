open Model.Ir
open Ts_syntax
open Ts_names
module L = Layout

let run_command_fn ~(model : model) =
  let doc = L.line "/** Exhaustively dispatches a command to its handler. */" in
  let throw = L.line "throw new Error(`Unhandled command: ${JSON.stringify(_)}`);" in
  let signature handlers =
    L.concat
      [
        L.line "export function runCommand<R>(";
        L.linef "  %s: %s<R>," handlers (handlers_type model);
        L.linef "  cmd: %s" (command_type model);
        L.line "): R {";
      ]
  in
  let body =
    match model.commands with
    | [] -> L.indent ~by:2 (L.concat [ L.line "const _: never = cmd;"; throw ])
    | commands ->
        let case (cs : command_spec) =
          L.concat
            [
              L.linef "case %s:" (string_lit cs.cmd_spec_name);
              L.linef "  return handlers.%s(cmd);" cs.cmd_spec_name;
            ]
        in
        let exhausted = if List.length commands = 1 then "cmd.tag" else "cmd" in
        L.indent ~by:2
          (L.concat
             [
               L.line "switch (cmd.tag) {";
               L.indent ~by:2
                 (L.concat
                    (List.map case commands
                    @ [
                        L.line "default: {";
                        L.indent ~by:2
                          (L.concat [ L.linef "const _: never = %s;" exhausted; throw ]);
                        L.line "}";
                      ]));
               L.line "}";
             ])
  in
  L.concat
    [
      doc;
      signature (if model.commands = [] then "_handlers" else "handlers");
      body;
      L.line "}";
      L.blank;
    ]

let audit_record_fn ~(model : model) =
  let no_events = rules_by_event model.event_rules = [] in
  let rule_id =
    if has_fns model then
      {|outcome.outcome === "unhandled" || outcome.outcome === "contract-violated" ? null : outcome.rule|}
    else {|outcome.outcome === "unhandled" ? null : outcome.rule|}
  in
  let commands =
    if model.commands = [] then L.line {|"orthos.commands": [],|}
    else
      L.text
        {|"orthos.commands":
  outcome.outcome === "transitioned"
    ? outcome.commands.map((c) => c.tag)
    : [],|}
  in
  L.concat
    [
      L.line "/** Builds a pure structured audit record for a step (zero I/O). */";
      L.line "export function toAuditRecord(";
      L.indent ~by:2
        (L.concat
           [
             L.line "entityId: string,";
             L.linef "fromState: %s," (state_type model);
             L.linef "%s: %s," (if no_events then "_event" else "event") (event_type model);
             L.linef "outcome: %s" (result_type model);
           ]);
      L.linef "): %s {" (audit_type model);
      L.indent ~by:2
        (L.concat
           [
             L.line "return {";
             L.indent ~by:2
               (L.concat
                  [
                    L.linef "\"orthos.domain\": %s," (string_lit model.domain);
                    L.linef "\"orthos.version\": %d," model.identity.version;
                    L.line {|"orthos.entity_id": entityId,|};
                    L.linef "\"orthos.event\": %s," (if no_events then {|""|} else "event.tag");
                    L.line {|"orthos.outcome": outcome.outcome,|};
                    L.linef "\"orthos.rule_id\": %s," rule_id;
                    L.text
                      {|"orthos.reason":
  outcome.outcome === "rejected" || outcome.outcome === "ignored"
    ? outcome.reason
    : null,
"orthos.from_state": fromState.tag,
"orthos.to_state": outcome.state.tag,|};
                    commands;
                  ]);
             L.line "};";
           ]);
      L.line "}";
      L.blank;
    ]

(* A state with payloads is built and tested through these, to keep TypeScript's
   narrowing of the union in step with its status *)
let narrowing ~(model : model) code =
  let read = Ts_identifiers.read_by code in
  let state = state_type model in
  let function_ name definition =
    L.when_ (Ts_identifiers.mem read name) (fun () -> L.concat [ L.text definition; L.blank ])
  in
  L.concat
    [
      function_ "makeState"
        (Printf.sprintf
           {|/** A state in status `T`, from exactly its fields. */
function makeState<T extends %s["tag"]>(fields: StateVariant<T>): %s {
  return fields as unknown as %s;
}|}
           state state state);
      function_ "isState"
        (Printf.sprintf
           {|/** Narrows `state` to the variant with status `tag`, to read its payload. */
function isState<T extends %s>(
  state: %s,
  tag: T,
): state is Extract<%s, { readonly tag: T }> {
  return state.tag === tag;
}|}
           (model_status_type model) state state);
    ]

(* The core: [configure], [create], [step], [runCommand], the audit record,
   [invariantErrors] and the pure functions' wrappers *)
let section ~mode ~(model : model) =
  let core =
    L.concat
      [
        L.when_ (has_configs model) (fun () -> Ts_config.configure_fn ~mode ~model);
        Ts_create.create_fn ~mode ~model model.initial;
        Ts_step.step_section ~mode ~model;
        run_command_fn ~model;
        audit_record_fn ~model;
        Ts_invariants.invariant_errors_fn ~mode ~model;
        L.when_ (has_fns model) (fun () -> Ts_fns.functions ~mode ~model);
      ]
  in
  L.concat [ core; narrowing ~model core ]
