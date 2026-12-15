module L = Layout

type t = { event : string; takes : (string * string) list; definition : L.t }

let function_ ~prefix ~result params body =
  let params = List.map (fun (name, ty) -> Printf.sprintf "%s: %s" name ty) params in
  L.concat
    [
      L.fit
        ~flat:(Printf.sprintf "%s(%s): %s {" prefix (String.concat ", " params) result)
        (L.concat
           [
             L.linef "%s(" prefix;
             L.indent ~by:2 (Ts_syntax.parameters params);
             L.linef "): %s {" result;
           ]);
      L.indent ~by:2 body;
      L.line "}";
    ]

let router ~prefix ~result params body =
  let name = Ts_identifiers.(parameter (read_by body)) in
  function_ ~prefix ~result (List.map (fun (p, ty) -> (name p, ty)) params) body

let make ~event ~event_type ~subject ~context ~result ~rules =
  let body = L.concat (List.concat_map (fun (_, rule) -> [ rule; L.blank ]) rules) in
  let read = Ts_identifiers.read_by body in
  let event_type =
    Printf.sprintf "Extract<%s, { readonly tag: %s }>" event_type (Ts_syntax.string_lit event)
  in
  let takes =
    subject
    :: List.filter (fun (name, _) -> Ts_identifiers.mem read name) (("event", event_type) :: context)
  in
  let unhandled = L.linef "return { outcome: \"unhandled\", %s };" (fst subject) in
  let definition =
    L.concat
      [
        L.linef "/** Handles `%s` (%s), in rule order. */" event
          (String.concat ", " (List.map fst rules));
        function_ ~prefix:("function handle" ^ event) ~result takes (L.concat [ body; unhandled ]);
        L.blank;
      ]
  in
  { event; takes; definition }

let definition handler = handler.definition

let call { event; takes; definition = _ } =
  Printf.sprintf "handle%s(%s)" event (String.concat ", " (List.map fst takes))

let case handler =
  L.concat
    [
      L.linef "case %s:" (Ts_syntax.string_lit handler.event); L.linef "  return %s;" (call handler);
    ]
