(** Timeout completeness check for waiting states (ASYNC-02).

    Flags non-terminal states entered by emitting a command with [replies] that have no transition
    on a timeout event (an event marked [timeout] or named [TimerFired]), unless the state is
    explicitly declared [waits indefinitely]. *)

val is_timeout_event : Ears.Ast.spec -> string -> bool
(** The event is a timer: marked [timeout], or named [TimerFired]. *)

val check : Ears.Ast.spec -> Ears.Finding.finding list
