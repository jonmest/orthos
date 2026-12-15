open Ears.Ast
open Model.Ir
open Layout

(* A random value of the given type, as an expression of the generated test *)
let value ~(model : model) = function
  | TInt -> "rand_int rng (-5) 105"
  | TBool -> "(rng () land 1) = 1"
  | TString -> "rand_str rng"
  | TEnum e -> Printf.sprintf "List.nth Core.%s.all (rng () mod List.length Core.%s.all)" e e
  | TRef alias ->
      let lits =
        String.concat "; "
          (List.map
             (fun s -> Printf.sprintf "Core.%s.%s" (Ocaml_syntax.status_module alias) s)
             (sub_machine_states model alias))
      in
      Printf.sprintf "(let all = [| %s |] in all.(rng () mod Array.length all))" lits
  | TNamed n -> (
      let constructed maker arg =
        Printf.sprintf "(match Core.%s.%s (%s) with Ok v -> v | Error _ -> assert false)"
          n.named_name maker arg
      in
      match n.named_base with
      | TString -> constructed "of_string" "rand_str rng"
      | TInt -> (
          match n.named_range with
          | Some { lo; hi } ->
              let l = Option.value lo ~default:(-5) in
              let h = Option.value hi ~default:(l + 100) in
              constructed "of_int" (Printf.sprintf "rand_int rng (%d) (%d)" l h)
          | None -> constructed "of_int" "rand_int rng (-5) 105")
      | TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> "rand_int rng (-5) 105")
  | TState _ ->
      let lits = String.concat "; " (List.map (fun s -> "Core." ^ s) model.states) in
      Printf.sprintf "(let all = [| %s |] in all.(rng () mod Array.length all))" lits
  | TSet _ | TMap _ -> "[]"

let random_event ~(model : model) =
  let events = rules_by_event model.event_rules in
  let last = List.length events - 1 in
  concat
    [
      line "let[@warning \"-32\"] random_event rng : Core.event =";
      indent ~by:2
        (match events with
        | [] -> linef "failwith \"no events defined in %s\"" model.domain
        | _ ->
            concat
              [
                linef "match rng () mod %d with" (List.length events);
                concat
                  (List.mapi
                     (fun idx ((ev_name, _) as event) ->
                       let case = if idx = last then "_" else string_of_int idx in
                       match Ocaml_events.event_params event with
                       | [] -> linef "| %s -> Core.%s" case ev_name
                       | ps ->
                           linef "| %s -> Core.%s { %s }" case ev_name
                             (String.concat "; "
                                (List.map
                                   (fun (pname, pty) ->
                                     Printf.sprintf "%s = %s" pname (value ~model pty))
                                   ps)))
                     events);
              ]);
      blank;
    ]
