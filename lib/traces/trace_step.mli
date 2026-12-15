type emitted_command = { cmd_name : string; cmd_args : Trace_types.value list }

type step_result =
  | StepTransitioned of {
      rule : string;
      state : (string * Trace_types.value) list;
      commands : emitted_command list;
    }
  | StepRejected of { rule : string; reason : string; state : (string * Trace_types.value) list }
  | StepIgnored of { rule : string; reason : string; state : (string * Trace_types.value) list }
  | StepUnhandled of { state : (string * Trace_types.value) list }

val eval_step :
  ?calls:Trace_types.call list ->
  Ears.Ast.spec ->
  state:(string * Trace_types.value) list ->
  event:string ->
  params:(string * Trace_types.value) list ->
  (step_result, Trace_types.eval_error) result
