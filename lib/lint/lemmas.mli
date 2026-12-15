(** Candidate lemmas for strengthening a proof ({!Smt.Safety.settle}'s [candidates]): cheap facts
    that are often inductive together and settle a property without Spacer. *)

val candidates :
  ?templates:bool ->
  Smt.Transition_system.t ->
  monitors:string list ->
  (Smt.Symbolic.state -> Z3.Expr.expr) list
(** For the spec of the system (elaborated, as lint encodes it): each invariant, that each state but
    the initial one is not entered, and for each temporal rule's monitor (by ID) that it stays
    closed, or that while it is open the status is not some state. With [templates], also {!Facts}'
    template facts (bounds of and relations between Int fields): more often enough, and slower. *)
