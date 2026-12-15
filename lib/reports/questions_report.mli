(** The output of [orthos harden --only questions]: text for a terminal, and JSON for tools (the
    same content). *)

type shown = {
  questions : (Lint.Questions.question * string option) list;
  guarantees : (Lint.Guarantees.t * string) list;
  temporal : (Lint.Questions.temporal_guarantee * string) list;
  all : bool;
}
(** What is shown: the questions (each with the ID its suggested rule gets, when it has one) and the
    unstated guarantees and temporal guarantees ({!Lint.Questions.temporal_guarantees}), each with
    its ID. By default the [limit] most surprising "yes" answers not recorded (and any answer that
    changed since it was recorded), and the [limit] most useful guarantees of each kind; with [all],
    every question (recorded ones too) and every guarantee. IDs are fresh in the spec
    ({!Lint.Questions.fresh_ids}), in the order shown. *)

val shown : ?all:bool -> ?limit:int -> Ears.Ast.spec -> Lint.Questions.result -> shown

val to_text : file:string -> Ears.Ast.spec -> Lint.Questions.result -> shown -> string
(** The report as text. [file] is the spec's path, for the command that records an answer. *)

val version : int
(** The schema version of {!to_json}. *)

val to_json : file:string -> Ears.Ast.spec -> Lint.Questions.result -> shown -> Yojson.Safe.t

val to_markdown : file:string -> Ears.Ast.spec -> Lint.Questions.result -> shown -> string
(** The review's sections ([orthos doc --as review --questions]): "Questions for the author" and
    "Unstated guarantees". *)
