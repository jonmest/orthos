open Ears.Ast
open Model.Ir
open Rust_syntax

type shape = Persist_state | No_fields | Fields of (string * ty) list

let shape (cs : command_spec) =
  match cs.cmd_spec_fields with
  | [] -> if cs.cmd_spec_name = "PersistState" then Persist_state else No_fields
  | fields -> Fields fields

let command_enum (model : model) = model.domain ^ "Command"
let state_struct (model : model) = model.domain ^ "State"

let typed_fields fields =
  String.concat ", " (List.map (fun (f, ty) -> f ^ ": " ^ rust_ty ty) fields)

let declaration (model : model) =
  let variant (cs : command_spec) =
    match shape cs with
    | Persist_state -> Layout.linef "PersistState(%s)," (state_struct model)
    | No_fields -> Layout.linef "%s," cs.cmd_spec_name
    | Fields fields -> Layout.linef "%s { %s }," cs.cmd_spec_name (typed_fields fields)
  in
  let name_arm (cs : command_spec) =
    let cmd = command_enum model in
    let pattern =
      match shape cs with
      | Persist_state -> Printf.sprintf "%s::PersistState(_)" cmd
      | No_fields -> Printf.sprintf "%s::%s" cmd cs.cmd_spec_name
      | Fields _ -> Printf.sprintf "%s::%s { .. }" cmd cs.cmd_spec_name
    in
    Layout.linef "%s => %s," pattern (string_lit cs.cmd_spec_name)
  in
  Layout.concat
    [
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces
        (Printf.sprintf "pub enum %s {" (command_enum model))
        (Layout.concat (List.map variant model.commands));
      Layout.blank;
      braces
        (Printf.sprintf "impl %s {" (command_enum model))
        (Layout.concat
           [
             docs [ "The command tag name." ];
             braces "pub fn name(&self) -> &'static str {"
               (if model.commands = [] then Layout.line "match *self {}"
                else braces "match self {" (Layout.concat (List.map name_arm model.commands)));
           ]);
      Layout.blank;
    ]

(* One required handler method per command, and the dispatcher over them *)
let handlers (model : model) =
  let trait = model.domain ^ "CommandHandlers" in
  let cmd = command_enum model in
  let required (cs : command_spec) =
    let meth = Names.rust_ident cs.cmd_spec_name in
    match shape cs with
    | Persist_state -> Layout.linef "fn %s(&mut self, state: %s) -> R;" meth (state_struct model)
    | No_fields -> Layout.linef "fn %s(&mut self) -> R;" meth
    | Fields fields -> Layout.linef "fn %s(&mut self, %s) -> R;" meth (typed_fields fields)
  in
  let dispatch (cs : command_spec) =
    let meth = Names.rust_ident cs.cmd_spec_name in
    match shape cs with
    | Persist_state -> Layout.linef "%s::PersistState(state) => handlers.%s(state)," cmd meth
    | No_fields -> Layout.linef "%s::%s => handlers.%s()," cmd cs.cmd_spec_name meth
    | Fields fields ->
        let names = String.concat ", " (List.map fst fields) in
        Layout.linef "%s::%s { %s } => handlers.%s(%s)," cmd cs.cmd_spec_name names meth names
  in
  Layout.concat
    (docs [ "Exhaustive handler trait: one required method per command." ]
    ::
    (if model.commands = [] then
       [
         Layout.linef "pub trait %s<R> {}" trait;
         Layout.blank;
         docs [ "Exhaustively dispatches a command to its handler." ];
         braces
           (Printf.sprintf "pub fn run_command<R, H: %s<R>>(_handlers: &mut H, cmd: %s) -> R {"
              trait cmd)
           (Layout.line "match cmd {}");
         Layout.blank;
       ]
     else
       [
         braces
           (Printf.sprintf "pub trait %s<R> {" trait)
           (Layout.concat (List.map required model.commands));
         Layout.blank;
         docs [ "Exhaustively dispatches a command to its handler." ];
         braces
           (Printf.sprintf "pub fn run_command<R, H: %s<R>>(handlers: &mut H, cmd: %s) -> R {" trait
              cmd)
           (braces "match cmd {" (Layout.concat (List.map dispatch model.commands)));
         Layout.blank;
       ]))

let layout (model : model) = Layout.concat [ declaration model; handlers model ]
