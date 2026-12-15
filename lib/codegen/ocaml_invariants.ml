open Ears.Ast
open Model.Ir
open Ocaml_syntax
open Ocaml_payload
open Ocaml_expr
open Layout

let restore_error_type ~has_migrations ~(model : model) =
  concat
    [
      line "type restore_error =";
      line "  | Unknown_version of int";
      line "  | Hash_mismatch of { version : int; hash : string }";
      line "  | Unknown_state of string";
      line "  | Bad_field of { field : string; expected : string }";
      line "  | Missing_field of string";
      line "  | Invariant of string";
      when_ has_migrations (fun () ->
          line "  | Host_contract of { field : string; clause : string }");
      when_ (has_fns model) (fun () -> line "  | Contract of contract_violation");
      blank;
    ]

let invariant_check ~model inv =
  let holds = emit_expr ~model ~params:[] inv.inv_predicate in
  match inv.inv_state with
  | None -> linef "(%S, %s);" inv.inv_rule_id holds
  | Some s ->
      linef "(%S, %s <> %s || %s);" inv.inv_rule_id (status_of ~prefix:"" ~model "state") s holds

let invariant_errors ~(model : model) =
  match model.invariants with
  | [] ->
      linef "let invariant_errors (_ : state)%s : restore_error list = []"
        (Ocaml_fns.context_param ~model ~reads:false ~calls:false)
  | invariants ->
      let calls = invariants_call_fns model in
      concat
        [
          linef "let invariant_errors (state : state)%s : restore_error list ="
            (Ocaml_fns.context_param ~model ~reads:(invariants_read_configs model) ~calls);
          Ocaml_fns.contracted ~calls ~broken:"[ Contract violation ]"
            (concat
               [
                 line "List.filter_map";
                 line "  (fun (rule, holds) -> if holds then None else Some (Invariant rule))";
                 line "  [";
                 indent ~by:4 (concat (List.map (invariant_check ~model) invariants));
                 line "  ]";
               ]);
        ]

(* The error vocabulary of [create] and [restore] (PERSIST-01 section 4), and the check of the
   invariants that apply in a state, in rule order. *)
let errors ~has_migrations ~(model : model) =
  concat
    [
      line "(* Why [create] or [restore] refuses a state. A field is a path in the";
      line "   persisted record, such as \"state.status\"; a rule the ID of a violated";
      linef "   invariant, or %S for the initial declaration. *)" initial_id;
      restore_error_type ~has_migrations ~model;
      line "(* The invariants the state violates, in rule order *)";
      invariant_errors ~model;
      blank;
    ]

let create_args ~model inputs =
  match (inputs, Ocaml_fns.context_param ~model ~reads:true ~calls:true) with
  | [], "" -> "()"
  | [], context -> String.trim context
  | fs, context ->
      (List.map (fun (f, ty) -> Printf.sprintf "~(%s : %s)" f (ocaml_ty ty)) fs |> String.concat " ")
      ^ context

let initial_values ~model (initial : initial) =
  (if has_payloads model then
     "payload = "
     ^ payload_variant ~prefix:"" ~model initial.init_state
         (List.map (fun (f, _) -> (f, f)) (payload_of model initial.init_state))
   else Printf.sprintf "status = %s" initial.init_state)
  :: List.filter_map
       (fun (f, ty) ->
         if f = model.state_field || is_payload_field model f then None
         else
           Some
             (match ty with
             | TSet _ -> f ^ " = []"
             | TMap _ when starts_empty ty -> f ^ " = []"
             | TMap _ | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ -> f))
       model.fields

(* The errors of the initial state: those of its declared condition, then of the invariants. *)
let initial_errors ~model (initial : initial) =
  let invariants = Printf.sprintf "invariant_errors state%s" (Ocaml_fns.context_arg model) in
  match initial.init_where with
  | None -> linef "let errors = %s in" invariants
  | Some predicate when calls_fns model [ predicate ] ->
      (* A call the predicate makes that breaks a contract is the error *)
      concat
        [
          line "let errors =";
          indent ~by:2
            (concat
               [
                 linef "match %s with" (emit_expr ~model ~params:[] predicate);
                 linef "| holds -> (if holds then [] else [ Invariant %S ]) @ %s" initial_id
                   invariants;
                 line "| exception Contract_breach violation -> [ Contract violation ]";
               ]);
          line "in";
        ]
  | Some predicate ->
      concat
        [
          line "let errors =";
          linef "  (if %s then [] else [ Invariant %S ]) @ %s"
            (emit_expr ~model ~params:[] predicate)
            initial_id invariants;
          line "in";
        ]

(* [create]: the initial state from explicit field values, given as labelled arguments, validated
   against the initial declaration and the invariants of its state. *)
let create ~(model : model) (initial : initial) =
  concat
    [
      line "(* The initial state with the given field values, or an [Invariant] error";
      linef "   for each condition they violate: %S for the initial declaration, or" initial_id;
      linef "   an invariant that applies in %s. The status starts at %s; Set and Map"
        initial.init_state initial.init_state;
      linef "   fields start empty%s. *)"
        (if model.enums = [] then "" else ", except maps keyed by an enum");
      linef "let create %s : (state, restore_error list) result ="
        (create_args ~model (initial_inputs model));
      indent ~by:2
        (concat
           [
             linef "let state = { %s } in" (String.concat "; " (initial_values ~model initial));
             initial_errors ~model initial;
             line "if errors = [] then Ok state else Error errors";
           ]);
      blank;
    ]
