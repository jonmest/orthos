(* A migration file ([.migrate]): how entities persisted by one version of
   a spec become entities of the next. It names the frozen snapshot of the
   old version and the new spec; its items say, per old state, which new
   state an entity moves to and how the new fields get their values.
   Expressions are spec expressions over the old spec's fields. *)

(* How a [set] gives a new field its value *)
type value =
  | Value of Ast.expr  (** computed from the old fields *)
  | Host of Ast.expr
      (** [host ensures P]: the shell computes the value at migration time; the checks assume only
          [P], in which the field's name denotes the new value *)

type assignment = { field : string; value : value }

type item_kind =
  | Clause of {
      source : string;  (** a state of the old spec *)
      guard : Ast.expr option;
      target : string;  (** a state of the new spec *)
      sets : assignment list;
    }
      (** [OldState [where guard] -> NewState [and set f = v, ...]]: the clauses of one old state
          are tried in file order and the first whose guard holds applies *)
  | Global_set of assignment list
      (** [set f = v, ...]: for every clause that does not set [f] itself *)
  | Drop of string list  (** [drop field a, b]: old fields whose data is discarded *)
  | Config_change of { config : string; before : Ast.expr; after : Ast.expr }
      (** [config c from B to A]: the deployment changes the configuration value [c] with this
          migration. Old entities were reached under a value [B] allows, migrated ones run under a
          value [A] allows; each is a predicate over [c], or a literal [v] for [c == v] *)

(* [line] is the 1-based source line of the item's ID *)
type item = { id : string; kind : item_kind; line : int }

type t = {
  name : string;  (** the domain migrated *)
  from_path : string;  (** the frozen old version, relative to the migration file *)
  to_path : string;  (** the new spec, relative to the migration file *)
  items : item list;
}
