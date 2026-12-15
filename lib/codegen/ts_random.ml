open Ears.Ast
open Model.Ir
open Ts_syntax
module L = Layout

let random_of ~rng values =
  Printf.sprintf "([%s] as const)[Math.floor(%s() * %d)]"
    (String.concat ", " (List.map string_lit values))
    rng (List.length values)

(* A random status of the sub-machine imported as [alias], for generated
   event params *)
let random_status ~(model : model) ~rng alias = random_of ~rng (sub_machine_states model alias)

(* A random value of enum [e], for generated event params *)
let random_enum ~(model : model) ~rng e = random_of ~rng (enum_values model e)

(* A random value of named type [n], for generated event params, from
   [base], a random value of its base: one in its range for a range type *)
let random_named ~mode ~rng ~base (n : named) =
  let int = int_of_number ~mode in
  let value =
    match n.named_range with
    | None -> base
    | Some { lo = Some lo; hi = Some hi } ->
        int (Printf.sprintf "%d + Math.floor(%s() * %d)" lo rng (hi - lo + 1))
    | Some { lo = Some lo; hi = None } -> int (Printf.sprintf "%d + Math.floor(%s() * 1000)" lo rng)
    | Some { lo = None; hi = Some hi } -> int (Printf.sprintf "%d - Math.floor(%s() * 1000)" hi rng)
    | Some { lo = None; hi = None } -> base
  in
  Printf.sprintf "((%s) as %s)" value n.named_name

type flavor = {
  function_name : string;
  list_name : string;
  random_string : string;
  random_number : string;
}

let random_param ~mode ~(model : model) (flavor : flavor) (pname, pty) =
  let sp = ts_field ~mode pname in
  let random_int = int_of_number ~mode flavor.random_number in
  match pty with
  | TBool -> Printf.sprintf "%s: rng() > 0.5" sp
  | TString -> Printf.sprintf "%s: %s" sp flavor.random_string
  | TRef alias -> Printf.sprintf "%s: %s" sp (random_status ~model ~rng:"rng" alias)
  | TEnum e -> Printf.sprintf "%s: %s" sp (random_enum ~model ~rng:"rng" e)
  | TSet _ -> Printf.sprintf "%s: []" sp
  | TMap _ -> Printf.sprintf "%s: {}" sp
  | TInt ->
      if List.mem_assoc "amount" (entity_fields model) then
        Printf.sprintf "%s: rng() > 0.3 ? state.%s : %s" sp (ts_field ~mode "amount") random_int
      else Printf.sprintf "%s: %s" sp random_int
  | TState _ -> Printf.sprintf "%s: state.tag" sp
  | TNamed n ->
      let base =
        match erase n.named_base with
        | TString -> flavor.random_string
        | TInt | TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> random_int
      in
      Printf.sprintf "%s: %s" sp (random_named ~mode ~rng:"rng" ~base n)

let candidate ~mode ~model flavor (ev_name, rules) =
  match (List.hd rules).params with
  | [] -> L.linef "{ tag: %S }," ev_name
  | params ->
      L.linef "{ tag: %S, %s }," ev_name
        (String.concat ", " (List.map (random_param ~mode ~model flavor) params))

let event_fn ~mode ~(model : model) flavor =
  let body =
    match rules_by_event model.event_rules with
    | [] -> L.linef "throw new Error(\"No events defined in %s\");" model.domain
    | events ->
        L.concat
          [
            L.linef "const %s: %s[] = [" flavor.list_name (Ts_names.event_type model);
            L.indent ~by:2 (L.concat (List.map (candidate ~mode ~model flavor) events));
            L.line "];";
            L.linef "return %s[Math.floor(rng() * %s.length)];" flavor.list_name flavor.list_name;
          ]
  in
  let name = Ts_identifiers.(parameter (read_by body)) in
  L.concat
    [
      L.linef "function %s(%s: () => number, %s: %s): %s {" flavor.function_name (name "rng")
        (name "state") (Ts_names.state_type model) (Ts_names.event_type model);
      L.indent ~by:2 body;
      L.line "}";
      L.blank;
    ]
