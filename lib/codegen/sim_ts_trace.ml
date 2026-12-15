open Ears.Ast
open Model.Ir
open Ts_names
module L = Layout

(* The simulation's trace is in ITF, which encodes every integer as
   {"#bigint": "<decimal>"}; [itf] also keeps it JSON-serializable, since
   JSON.stringify throws on bigint. *)

let itf_field ~mode (fname, fty) =
  let sf = Ts_syntax.ts_field ~mode fname in
  match erase fty with
  | TInt -> L.linef "%s: itf(state.%s)," fname sf
  | TBool | TString | TRef _ | TEnum _ -> L.linef "%s: state.%s," fname sf
  | TSet _ -> L.linef "%s: { \"#set\": itf(state.%s) }," fname sf
  | TMap _ -> L.linef "%s: itf(state.%s)," fname sf
  | TState _ -> L.linef "%s: { tag: state.%s }," fname sf
  | TNamed _ -> invalid_arg "Sim_ts: a named type left after erasure"

(* A rejected, ignored, or unhandled step is recorded like any other: the
   unchanged state with no commands. The outcome and rule go into the
   state's #meta, for reading traces. *)
let step_meta ~(model : model) =
  L.concat
    [
      L.linef "type StepMeta = { readonly outcome: %s[\"outcome\"]; readonly rule?: string };"
        (result_type model);
      L.blank;
      (* With no events there is no step to describe *)
      L.when_
        (rules_by_event model.event_rules <> [])
        (fun () ->
          L.concat
            [
              L.linef "function stepMeta(res: %s): StepMeta {" (result_type model);
              L.linef "  return res.outcome === \"unhandled\"%s"
                (if has_fns model then " || res.outcome === \"contract-violated\"" else "");
              L.line "    ? { outcome: res.outcome }";
              L.line "    : { outcome: res.outcome, rule: res.rule };";
              L.line "}";
              L.blank;
            ]);
    ]

(* A payload field is in the trace only in its states *)
let payload_fn ~mode ~(model : model) =
  let case (st, fs) =
    L.concat
      [
        L.linef "case %S:" st;
        L.indent ~by:2
          (L.concat
             [
               L.line "return {";
               L.indent ~by:2 (L.concat (List.map (itf_field ~mode) fs));
               L.line "};";
             ]);
      ]
  in
  L.when_ (has_payloads model) (fun () ->
      L.concat
        [
          L.linef "function itfPayload(state: %s): Record<string, unknown> {" (state_type model);
          L.indent ~by:2
            (L.concat
               [
                 L.line "switch (state.tag) {";
                 L.indent ~by:2
                   (L.concat
                      (List.map case model.payloads @ [ L.line "default:"; L.line "  return {};" ]));
                 L.line "}";
               ]);
          L.line "}";
          L.blank;
        ])

(* The configuration is a variable of the trace that never changes *)
let config_var ~mode ~(model : model) =
  let value (c : config_decl) =
    let sf = Ts_syntax.ts_field ~mode c.config_name in
    match erase c.config_ty with
    | TInt -> Printf.sprintf "%s: itf(config.%s)" c.config_name sf
    | TBool | TString | TEnum _ | TRef _ | TState _ | TNamed _ | TSet _ | TMap _ ->
        Printf.sprintf "%s: config.%s" c.config_name sf
  in
  L.when_ (has_configs model) (fun () ->
      L.linef "config: { %s }," (String.concat ", " (List.map value model.configs)))

let to_itf_state ~mode ~(model : model) =
  let fields = entity_fields model in
  let params =
    [ "index: number"; Printf.sprintf "state: %s" (state_type model) ]
    @ (if has_configs model then [ Printf.sprintf "config: %s" (config_type model) ] else [])
    @ [
        (* With no commands there are none to record *)
        Printf.sprintf "%s: readonly %s[]"
          (if model.commands = [] then "_commands" else "commands")
          (command_type model);
      ]
    @ (if has_fns model then [ "calls: readonly unknown[]" ] else [])
    @ [ "meta?: StepMeta" ]
  in
  L.concat
    [
      L.line "function toItfState(";
      L.indent ~by:2 (Ts_syntax.parameters params);
      L.line ") {";
      L.indent ~by:2
        (L.concat
           [
             L.line "return {";
             L.indent ~by:2
               (L.concat
                  [
                    L.line {|"#meta": { index, ...meta },|};
                    config_var ~mode ~model;
                    (* The pure-function calls that led to the state, as a variable of the
                       trace: verify checks them against their contracts and evaluates the
                       spec's calls with them *)
                    L.when_ (has_fns model) (fun () -> L.line "calls,");
                    L.line "current: {";
                    L.indent ~by:2
                      (L.concat
                         [
                           L.linef "%s: { tag: state.tag }," model.state_field;
                           L.concat (List.map (itf_field ~mode) fields);
                           L.when_ (has_payloads model) (fun () -> L.line "...itfPayload(state),");
                         ]);
                    L.line "},";
                    L.line "lastEmitted: {";
                    (* With no commands the Command type is [never], which has no [tag] *)
                    L.indent ~by:2
                      (if model.commands = [] then L.line {|"#set": [],|}
                       else L.line {|"#set": commands.map((c) => ({ tag: c.tag })),|});
                    L.line "},";
                  ]);
             L.line "};";
           ]);
      L.line "}";
      L.blank;
    ]

(* The shell's functions, each call recorded in [calls] *)
let recording ~(model : model) =
  let wrapper (f : fn_decl) =
    let params = String.concat ", " (List.map fst f.fn_params) in
    L.concat
      [
        L.linef "%s: (%s) => {" f.fn_name params;
        L.indent ~by:2
          (L.concat
             [
               L.linef "const result = fns.%s(%s);" f.fn_name params;
               L.linef "calls.push({ fn: %S, args: itf([%s]), result: itf(result) });" f.fn_name
                 params;
               L.line "return result;";
             ]);
        L.line "},";
      ]
  in
  L.when_ (has_fns model) (fun () ->
      L.concat
        [
          L.linef "function recording(fns: %s, calls: unknown[]): %s {" (functions_type model)
            (functions_type model);
          L.indent ~by:2
            (L.concat
               [
                 L.line "return {";
                 L.indent ~by:2 (L.concat (List.map wrapper model.fns));
                 L.line "};";
               ]);
          L.line "}";
          L.blank;
        ])

let section ~mode ~(model : model) =
  let trace =
    L.concat
      [ step_meta ~model; payload_fn ~mode ~model; to_itf_state ~mode ~model; recording ~model ]
  in
  L.concat
    [
      L.when_
        Ts_identifiers.(mem (read_by trace) "itf")
        (fun () -> L.concat [ L.text Runtime.ts_itf; L.blank ]);
      trace;
    ]
