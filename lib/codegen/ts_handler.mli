(** The focused handler of one event, which a core's [step] and a system's [step] route to. *)

type t

val make :
  event:string ->
  event_type:string ->
  subject:string * string ->
  context:(string * string) list ->
  result:string ->
  rules:(string * Layout.t) list ->
  t
(** [handle<Event>], which tries the [rules] (each with its ID) in order and returns [unhandled]
    when none applies. It takes the [subject] it steps (the state or the world, with its type), and
    of the event, a variant of [event_type], and the [context] only what its rules read. *)

val definition : t -> Layout.t

val case : t -> Layout.t
(** The case of [switch (event.tag)] that returns the handler's result. *)

val call : t -> string
(** The call of the handler, on arguments named as its parameters. *)

val router : prefix:string -> result:string -> (string * string) list -> Layout.t -> Layout.t
(** [prefix(params): result {] and the body: an exported function, which names each parameter its
    body does not read as unused. *)
