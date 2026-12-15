open Model.Ir

(* The status of [state]: with payloads it is the payload's constructor,
   read through the [status] getter of the module ([prefix]) *)
let status_of ~prefix ~(model : model) state =
  if has_payloads model then Printf.sprintf "(%sstatus %s)" prefix state
  else Printf.sprintf "%s.%sstatus" state prefix

(* A constructor of the payload with the given field expressions *)
let payload_variant ~prefix ~(model : model) st values =
  match payload_of model st with
  | [] -> Printf.sprintf "%sPayload.%s" prefix st
  | _ ->
      Printf.sprintf "%sPayload.%s { %s }" prefix st
        (String.concat "; " (List.map (fun (f, v) -> if f = v then f else f ^ " = " ^ v) values))

(* A match on the payload of [state] that gives [some f] in the states
   that hold field [f] and [none] in the others, every constructor named
   (a wildcard would be a fragile match) *)
let payload_match ~prefix ~(model : model) ~state f ~some ~none =
  let holds st = List.mem_assoc f (payload_of model st) in
  let pattern st =
    match payload_of model st with
    | [] -> Printf.sprintf "%sPayload.%s" prefix st
    | _ when holds st -> Printf.sprintf "%sPayload.%s { %s; _ }" prefix st f
    | _ -> Printf.sprintf "%sPayload.%s _" prefix st
  in
  let holders, others = List.partition holds model.states in
  Printf.sprintf "(match %s.%spayload with %s -> %s%s)" state prefix
    (String.concat " | " (List.map pattern holders))
    (some f)
    (match others with
    | [] -> ""
    | _ -> Printf.sprintf " | %s -> %s" (String.concat " | " (List.map pattern others)) none)

(* The value of payload field [f] of [state]; the type checker
   guarantees it is read only in a state that holds it *)
let payload_read ~prefix ~(model : model) ~state f =
  payload_match ~prefix ~model ~state f ~some:Fun.id ~none:"assert false"
