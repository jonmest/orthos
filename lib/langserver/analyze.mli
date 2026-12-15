(** Run the lint pipeline in-process on a document's text. *)

type t = {
  findings : Ears.Finding.finding list;
  evidence : Ears.Finding.evidence list option;
      (** how strongly each safety rule was established; [None] when the checks did not get that far
      *)
}

val run : path:string -> string -> t
(** Check the text of the document at [path] (which locates its imports). A [.orthos] document gets
    the full [orthos lint] pipeline; a [.migrate] document only a syntax check, since checking a
    migration needs the two spec files it names; a [.system] document the system checks and proofs
    of [orthos lint], with its member specs read from disk. Never raises: a crash in a checker
    becomes a finding. The result's lines are 1-based. *)
