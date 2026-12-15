open Model.Ir

(* The enum of a spec's statuses with the fields each holds *)
let payload_enum (model : model) = model.domain ^ "Payload"

(* The status of a state, as an expression over [state] (a struct or a
   reference to one): with payloads it is the payload's variant *)
let status_of ~(model : model) state =
  if has_payloads model then state ^ ".status()" else state ^ ".status"

(* A variant of the payload enum with the given field expressions *)
let payload_variant ~prefix ~(model : model) st values =
  match payload_of model st with
  | [] -> Printf.sprintf "%s%s::%s" prefix (payload_enum model) st
  | _ ->
      Printf.sprintf "%s%s::%s { %s }" prefix (payload_enum model) st
        (String.concat ", " (List.map (fun (f, v) -> f ^ ": " ^ v) values))

(* A match on the payload of [state] that gives [some f] (over the bound
   reference [f]) in the states that hold the field, and [none] in the
   others *)
let payload_match ~prefix ~(model : model) ~state f ~some ~none =
  let holders = List.filter (fun st -> List.mem_assoc f (payload_of model st)) model.states in
  let arms =
    String.concat " | "
      (List.map
         (fun st -> Printf.sprintf "%s%s::%s { %s, .. }" prefix (payload_enum model) st f)
         holders)
  in
  let others =
    if List.length holders < List.length model.states then Printf.sprintf ", _ => %s" none else ""
  in
  Printf.sprintf "match &%s.payload { %s => %s%s }" state arms (some f) others

(* The value of payload field [f] of [state], owned; the type checker
   guarantees it is read only in a state that holds it *)
let payload_read ~prefix ~(model : model) ~state f =
  payload_match ~prefix ~model ~state f
    ~some:(fun f -> f ^ ".clone()")
    ~none:(Printf.sprintf "unreachable!(\"%s is read only in its states\")" f)
