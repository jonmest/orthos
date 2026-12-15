(** A system file's declarations as text, for the documents about it. *)

val param : Ears.System_ast.param -> string
(** [next: String], or [per points c_min: Int]. *)

val event : Ears.System_ast.event -> string
(** [StageHost(next: String, per points c_min: Int)], or [CommitHost]. *)

val component : Ears.System_ast.component -> string
(** [many remotes: Remote by String on points via point], or [one host: HostRelease]. *)

val lines : string -> string array
(** The source's lines, for {!rule} and {!invariant}. *)

val rule : string array -> Ears.System_ast.rule -> string
(** A system rule as written, on one line and without its ID. *)

val invariant : string array -> Ears.System_ast.invariant -> string
