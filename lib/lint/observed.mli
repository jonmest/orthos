(** Guarantee candidates seen in production (FIND-03): the facts that held in every state a log
    shows. They join the templates' candidates in {!Guarantees.find}, so only those the spec proves
    are shown, as unstated guarantees: what production relied on that the spec also guarantees, but
    no rule states.

    Unlike the templates, they need no constant the spec mentions (a bound is the least or greatest
    value the log shows) and no link between the fields in the rules (a relation or a sum is tried
    for every pair or triple of Int fields of one type that the log never contradicts). *)

type observation = {
  status : string;
  ints : (string * int) list;  (** the Int entity fields, plain or of a named Int type *)
  bools : (string * bool) list;
}
(** One state of an entity, as the log shows it. *)

val candidates : Ears.Ast.spec -> observation list -> (Facts.t * int) list
(** The facts that hold in every observation (those about a state, in every observation in it), each
    with its score as {!Facts.templates} gives them. None without observations. *)
