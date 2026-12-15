(** Recognised patterns (FIND-08): shapes of a spec that experienced engineers ask pointed questions
    of. Each recognised pattern adds questions to [orthos harden --only questions], answered by the
    same engines (each is the negation of a temporal absence), with a reason that names the pattern.
    A pattern is a hint for a question, never a finding: the spec may be right.

    - {b Saga}: an effect (an [irreversible] command, one that [acquires], or one named like a
      charge, transfer or reservation), and a terminal state that sounds like a failure. Is the
      effect compensated on every path to the failure?
      [Once C is emitted, can T be entered with none of K emitted?], where K are the commands that
      undo something (irreversible ones other than C, or named like a refund, release or reversal).
    - {b Lease}: a pair of commands named as an acquire and its release ([ReserveSeat] and
      [ReleaseSeat], [Lock] and [Unlock]) whose acquire declares no resource ([acquires r] is
      checked by [leaked-obligation] already). Can the lifecycle end while it is held?
    - {b Recurring}: a command a rule emits without changing the state (a charge per period), and a
      state that is not terminal but sounds final ([Cancelled]). Can the command still be emitted
      after it? *)

type kind = Saga | Lease | Recurring

val string_of_kind : kind -> string

type hint = {
  kind : kind;
  key : string;  (** [saga:C:T], [lease:A:R], [recurring:S:C] *)
  text : string;
  after : Ears.Ast.occurrence list;
  never : Ears.Ast.occurrence list;
  until : Ears.Ast.occurrence list;
      (** the absence the question breaks: once [after], does a step do [never] before [until]? *)
  trigger : string option;  (** the state the question is about, if it is about one *)
  reason : string;  (** names the pattern and what it was recognised from *)
}

val recognise : Ears.Ast.spec -> marked:string list -> hint list
(** The questions of the patterns in the spec. [marked] states are asked about already (the
    after-state questions), so no recurring question repeats them. *)

val sounds_final : string -> bool
(** A name that usually means the lifecycle is over ([Cancelled], [Closed], [Expired]). *)
