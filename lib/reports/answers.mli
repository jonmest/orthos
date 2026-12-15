(** Recorded answers to [orthos harden --only questions]: the questions whose answer the author
    confirmed as intended, so that they are not asked again while the answer stays the same.

    They live in a file next to the spec ([escrow.questions.json] for [escrow.orthos]), not in the
    spec: an answer is a review decision about the spec, not part of what it means, and the language
    stays small. A "no, that is wrong" answer is not recorded at all: it becomes the suggested rule,
    pasted into the spec, where lint checks it. The file also lists the states the author marked for
    the after-state questions. Each answer keeps the question's text and the answer that was
    confirmed, so a reviewer reads the file without running anything, and an answer that changes
    later brings the question back. *)

type entry = {
  key : string;  (** the question's key *)
  text : string;  (** the question as it was asked *)
  answer : bool;  (** the confirmed answer: [true] for "yes" *)
}

type t = { spec : string; marked : string list; entries : entry list }

val default_path : string -> string
(** The answers file next to a spec: [escrow.orthos] gives [escrow.questions.json]. *)

val empty : spec:string -> t
(** No answers yet, for the spec file name (without its directory). *)

val recorded : t -> (string * bool) list
(** The answers by question key. *)

val record : t -> Lint.Questions.question -> t
(** Record the question's current answer, replacing any earlier one. *)

val to_string : t -> string

val of_string : string -> (t, string) result
(** Read an answers file: an error says what is wrong. *)
