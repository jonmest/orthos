(* An equivalence map file ([.equiv]): how the states of one spec
   correspond to the states of a rewritten one, for [orthos diff --require equivalent]. It
   uses the clause syntax of migration files: a forward clause maps a
   state of the old spec (and its fields) to one of the new spec, and a
   [reverse] clause maps a state of the new spec back to the old state it
   stands for, which a state that several old states merge into needs.
   Expressions of a forward clause read the old spec's fields; those of a
   reverse clause read the new spec's. *)

type item_kind =
  | Forward of Migration_ast.item_kind
      (** a migration item: a clause, a global set, a drop, or a config change (which an equivalence
          map refuses) *)
  | Reverse of {
      source : string;  (** a state of the new spec *)
      guard : Ast.expr option;
      target : string;  (** a state of the old spec *)
      sets : Migration_ast.assignment list;
    }
      (** [reverse New [where guard] -> Old [and set f = v, ...]]: the reverse clauses of one new
          state are tried in file order and the first whose guard holds applies *)

(* [line] is the 1-based source line of the item's ID *)
type item = { id : string; kind : item_kind; line : int }
type t = { name : string;  (** the domain of both specs *) items : item list }
