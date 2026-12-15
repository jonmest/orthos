module L = Layout
module C = System_ts_ctx

(* An event whose per-member param misses a member's value is refused before any rule runs, the
   world unchanged *)
let per_checks (c : C.t) (ev : Ears.System_ast.event) =
  let field = Ts_syntax.ts_field ~mode:c.mode in
  List.map
    (fun (param, pop) ->
      L.concat
        [
          L.linef "for (const key of Object.keys(world.%s)) {" (field pop);
          L.linef "  if (!hasKey(event.%s, key)) {" (field param);
          L.linef
            "    return { outcome: \"invalid\", reason: `%s has no value for \
             %s[${JSON.stringify(key)}]`, world };"
            param pop;
          L.line "  }";
          L.line "}";
        ])
    (Ears.System_ast.per_params ev)

let step_fn (c : C.t) handlers =
  let case ((ev : Ears.System_ast.event), handler) =
    match per_checks c ev with
    | [] -> Ts_handler.case handler
    | checks ->
        L.concat
          [
            L.linef "case %s: {" (Ts_syntax.string_lit ev.ev_name);
            L.indent ~by:2 (L.concat (checks @ [ L.linef "return %s;" (Ts_handler.call handler) ]));
            L.line "}";
          ]
  in
  let route =
    match handlers with
    | [] -> L.line {|return { outcome: "unhandled", world };|}
    | _ :: _ ->
        L.concat
          [
            L.line "switch (event.tag) {";
            L.indent ~by:2 (L.concat (List.map case handlers));
            L.line "}";
          ]
  in
  L.concat
    [
      L.line "/** Applies one system event atomically across all affected components. */";
      Ts_handler.router ~prefix:"export function step" ~result:(C.outcome_ty c)
        (("world", C.world_ty c) :: ("event", C.event_ty c) :: C.context_params c)
        route;
    ]

let generate_in_modes ~mode (loaded : System.Load.t) =
  let c = { C.loaded; mode } in
  let handlers = List.map (fun ev -> (ev, System_ts_rules.handler c ev)) loaded.system.events in
  let definitions = List.map (fun (_, handler) -> Ts_handler.definition handler) handlers in
  let steps = L.concat (definitions @ [ step_fn c handlers ]) in
  Layout.render
    (L.concat
       [
         System_ts_types.header ~mode ~sys:loaded.system;
         System_ts_types.imports c;
         System_ts_types.section c;
         Ts_helpers.called_by ~mode steps;
         steps;
       ])

let generate ?(use_number = false) ?(use_camel = false) (loaded : System.Load.t) : string =
  generate_in_modes ~mode:(Ts_syntax.mode_of_flags ~use_number ~camel:use_camel) loaded
