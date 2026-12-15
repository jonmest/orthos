open Model.Ir
open Ocaml_syntax
open Layout

(* [PersistState] carries the state to persist unless the spec gives it fields of its own. *)
let carries_state (cs : command_spec) = cs.cmd_spec_name = "PersistState" && cs.cmd_spec_fields = []

let command_type ~(model : model) =
  concat
    [
      line "type command =";
      concat
        (List.map
           (fun (cs : command_spec) ->
             if carries_state cs then line "  | PersistState of state"
             else
               match cs.cmd_spec_fields with
               | [] -> linef "  | %s" cs.cmd_spec_name
               | fields ->
                   linef "  | %s of { %s }" cs.cmd_spec_name
                     (String.concat "; "
                        (List.map
                           (fun (fname, fty) -> Printf.sprintf "%s : %s" fname (ocaml_ty fty))
                           fields)))
           model.commands);
      blank;
    ]

let handler_signature (cs : command_spec) =
  if carries_state cs then "state -> 'r"
  else
    match cs.cmd_spec_fields with
    | [] -> "unit -> 'r"
    | fields ->
        String.concat " -> "
          (List.map (fun (fname, fty) -> Printf.sprintf "%s:%s" fname (ocaml_ty fty)) fields)
        ^ " -> 'r"

let handlers_type ~(model : model) =
  concat
    [
      line "type 'r command_handlers = {";
      concat
        (List.map
           (fun (cs : command_spec) ->
             linef "  %s : %s;" (handler_field cs.cmd_spec_name) (handler_signature cs))
           model.commands);
      line "}";
      blank;
    ]

let command_name_arm (cs : command_spec) =
  let pattern =
    if carries_state cs then "PersistState _"
    else if cs.cmd_spec_fields = [] then cs.cmd_spec_name
    else cs.cmd_spec_name ^ " _"
  in
  linef "  | %s -> %S" pattern cs.cmd_spec_name

let run_arm (cs : command_spec) =
  let handler = handler_field cs.cmd_spec_name in
  if carries_state cs then linef "  | PersistState state -> handlers.%s state" handler
  else
    match cs.cmd_spec_fields with
    | [] -> linef "  | %s -> handlers.%s ()" cs.cmd_spec_name handler
    | fields ->
        let names = List.map fst fields in
        linef "  | %s { %s } -> handlers.%s %s" cs.cmd_spec_name (String.concat "; " names) handler
          (String.concat " " (List.map (fun n -> "~" ^ n) names))

let commands ~(model : model) =
  if model.commands = [] then concat [ text Runtime.ocaml_no_commands; blank ]
  else
    concat
      [
        command_type ~model;
        line "let command_name = function";
        concat (List.map command_name_arm model.commands);
        blank;
        line "(* Exhaustive handler record: one required function per command *)";
        handlers_type ~model;
        line "let run_command (handlers : 'r command_handlers) (cmd : command) : 'r =";
        line "  match cmd with";
        concat (List.map run_arm model.commands);
        blank;
      ]
