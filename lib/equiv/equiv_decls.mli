(** Obligation 1: the declarations of the two specs agree. *)

val declarations : map:Ears.Equiv_map.t -> Ears.Ast.spec -> Ears.Ast.spec -> Equiv_issue.issue list
