open Model.Ir
open Ts_syntax
module L = Layout

let unknown_event = L.line {|return { ok: false, errors: [{ kind: "unknown-event", tag }] };|}

(* The local that holds an event parameter *)
let local ~mode pname = Ts_parsers.clean_local ~mode ~reserved:[ "raw"; "tag"; "errors" ] pname

let read_param ~mode ~model (pname, pty) =
  let field = ts_field ~mode pname in
  let name_arg = if field = pname then "" else ", " ^ string_lit pname in
  L.linef "const %s = readField(raw, %s, errors, %s%s);" (local ~mode pname) (string_lit field)
    (Ts_parsers.event_parser ~model pty)
    name_arg

let case_with_params ~mode ~model ev_name params =
  let guard =
    "errors.length > 0 || "
    ^ String.concat " || "
        (List.map (fun (pname, _) -> local ~mode pname ^ " === undefined") params)
  in
  let fields =
    Printf.sprintf "tag: %s" (string_lit ev_name)
    :: List.map
         (fun (pname, _) ->
           Ts_parsers.prop_assign ~field:(ts_field ~mode pname) ~local:(local ~mode pname))
         params
  in
  let flat = Printf.sprintf "return { ok: true, event: { %s } };" (String.concat ", " fields) in
  L.concat
    [
      L.line "const errors: EventError[] = [];";
      L.concat (List.map (read_param ~mode ~model) params);
      L.blank;
      block (if_head guard) (L.line "return { ok: false, errors };");
      L.blank;
      L.fit ~flat
        (L.concat
           [
             L.line "return {";
             L.indent ~by:2
               (L.concat [ L.line "ok: true,"; object_lit ~prefix:"event: " ~suffix:"," fields ]);
             L.line "};";
           ]);
    ]

let event_case ~mode ~model (ev_name, rules) =
  let tag = string_lit ev_name in
  match (List.hd rules).params with
  | [] ->
      L.concat [ L.linef "case %s:" tag; L.linef "  return { ok: true, event: { tag: %s } };" tag ]
  | params ->
      L.concat
        [
          L.linef "case %s: {" tag;
          L.indent ~by:2 (case_with_params ~mode ~model ev_name params);
          L.line "}";
        ]

let switch_on_tag ~mode ~model grouped_events =
  let cases = List.map (event_case ~mode ~model) grouped_events in
  L.concat
    [
      L.line "switch (tag) {";
      L.indent ~by:2 (L.concat (cases @ [ L.line "default:"; L.indent ~by:2 unknown_event ]));
      L.line "}";
    ]

let parse_event_fn ~mode ~(model : model) =
  let grouped_events = rules_by_event model.event_rules in
  L.concat
    [
      L.linef "/** Validates raw input into a typed `%sEvent`, or returns all validation errors. */"
        model.domain;
      L.linef "export function parseEvent(raw: unknown): %sParseEventResult {" model.domain;
      L.indent ~by:2
        (L.concat
           [
             L.text
               {|if (!isRecord(raw)) {
  return { ok: false, errors: [{ kind: "bad-field", field: "", expected: "an event object" }] };
}

if (!hasOwn(raw, "tag")) {
  return { ok: false, errors: [{ kind: "missing-field", field: "tag" }] };
}

const tag = raw["tag"];|};
             (match grouped_events with
             | [] -> unknown_event
             | _ :: _ -> switch_on_tag ~mode ~model grouped_events);
           ]);
      L.line "}";
      L.blank;
    ]
