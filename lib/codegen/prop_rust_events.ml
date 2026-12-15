open Ears.Ast
open Model.Ir
open Rust_syntax

(* A random value expression for a parameter type *)
let random_value (model : model) = function
  | TInt -> "rng.range_i64(-5, 105)"
  | TBool -> "(rng.next_u64() & 1) == 1"
  | TString -> "rng.pick_str()"
  | TEnum e -> Printf.sprintf "%s::ALL[(rng.next_u64() as usize) %% %s::ALL.len()]" e e
  | TRef alias ->
      let literals =
        List.map
          (fun s -> Rust_syntax.status_enum alias ^ "::" ^ s)
          (sub_machine_states model alias)
      in
      Printf.sprintf "{ let all = [%s]; all[(rng.next_u64() as usize) %% all.len()] }"
        (String.concat ", " literals)
  | TNamed n -> (
      match n.named_base with
      | TString -> Printf.sprintf "%s::try_from(rng.pick_str()).unwrap()" n.named_name
      | TInt -> (
          match n.named_range with
          | Some { lo; hi } ->
              let l = Option.value lo ~default:(-5) in
              let h = Option.value hi ~default:(l + 100) in
              Printf.sprintf "%s::try_from(rng.range_i64(%d, %d)).unwrap()" n.named_name l h
          | None -> Printf.sprintf "%s::try_from(rng.range_i64(-5, 105)).unwrap()" n.named_name)
      | TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> "rng.range_i64(-5, 105)"
      )
  | TState _ ->
      let literals = List.map (fun s -> "Status::" ^ s) model.states in
      Printf.sprintf "{ let all = [%s]; all[(rng.next_u64() as usize) %% all.len()] }"
        (String.concat ", " literals)
  | TSet _ | TMap _ -> "Default::default()"

let random_event (model : model) =
  let event_ty = model.domain ^ "Event" in
  let grouped = rules_by_event model.event_rules in
  let last = List.length grouped - 1 in
  let arm idx (ev_name, rules) =
    let pattern = if idx = last then "_" else string_of_int idx in
    match (List.hd rules).params with
    | [] -> Layout.linef "%s => %s::%s," pattern event_ty ev_name
    | params ->
        let inits =
          List.map
            (fun (pname, pty) -> Printf.sprintf "%s: %s" pname (random_value model pty))
            params
        in
        Layout.linef "%s => %s::%s { %s }," pattern event_ty ev_name (String.concat ", " inits)
  in
  Layout.concat
    [
      Layout.line "#[allow(dead_code)]";
      braces
        (Printf.sprintf "fn random_event(rng: &mut Rng) -> %s {" event_ty)
        (if grouped = [] then Layout.linef "panic!(\"no events defined in %s\");" model.domain
         else
           braces
             (Printf.sprintf "match (rng.next_u64() as usize) %% %d {" (List.length grouped))
             (Layout.concat (List.mapi arm grouped)));
      Layout.blank;
    ]
