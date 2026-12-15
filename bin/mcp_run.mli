(** Running the orthos executable as a subprocess. *)

type run = Finished of { code : int; stdout : string; stderr : string } | Timed_out

val run_cli : timeout:int -> string list -> run
(** Run orthos with the arguments. The child gets no stdin (it is the protocol's), and its output
    goes to files, so a chatty child cannot fill a pipe and hang. It is killed when it outlives
    [timeout] seconds. *)
