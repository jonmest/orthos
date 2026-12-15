(** The Markdown rendering of a review. *)

val path_text : Ears.Finding.counterexample -> string
val to_markdown : Review_model.t -> string

val finding_lines : Ears.Finding.finding -> string list
(** A finding as a Markdown list item, with its witness and paths nested under it. *)

val path_lines : string -> Ears.Finding.counterexample -> string list
(** A path as a nested Markdown list under [label]: the initial state, then per step the event, the
    rule and what changed. *)
