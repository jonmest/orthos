type command = NoCommand

let command_name = function NoCommand -> ""

(* Exhaustive handler record: unit when the spec declares no commands *)
type 'r command_handlers = unit

let run_command (_handlers : 'r command_handlers) (cmd : command) : 'r =
  match cmd with
  | NoCommand -> invalid_arg "run_command: no commands defined"
