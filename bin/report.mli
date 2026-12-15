(** One command run's report: how findings reach the user. *)

type format = Text | Json

(** The formats of the documents [review] and [diff] write. *)
type document_format = Markdown | Document_json

type report = {
  format : format;
  command : string;
  file : string;
  trace : string option;
  mutable found : Ears.Report.located list;  (** newest first *)
  mutable evidence : Ears.Finding.evidence list option;  (** lint's, once known *)
  mutable assumes : (string * string list) list;
      (** lint's: the contracts each safety rule's evidence assumes *)
  load_error : int;  (** the exit status when a spec cannot be loaded *)
}
(** In text mode findings and status lines go to stderr as they occur; in JSON mode findings are
    collected and printed as one document on stdout when the run ends, and nothing else is printed.
*)

val start_report : ?trace:string -> ?load_error:int -> format -> string -> string -> report

val emit : report -> Ears.Report.located list -> text:(unit -> unit) -> unit
(** Report findings; [text] prints them in text mode. *)

val say : report -> ('a, unit, string, unit) format4 -> 'a
(** A status line, printed only in text mode. *)

val finish : report -> int -> int
(** Close the report (printing the JSON document in JSON mode) and return the exit code. *)

val abort : report -> int -> 'a
(** End a run that cannot go on. *)

val located : string -> Ears.Finding.finding list -> Ears.Report.located list
val print_finding : ?indent:string -> file:string -> Ears.Finding.finding -> unit
