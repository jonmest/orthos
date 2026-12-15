(** Soundness of [set_status] (BUG-09). A sub-machine value holds only its status, so a parent that
    forces a child into a state cannot establish the child's state-driven invariants over its own
    fields there. *)

val check :
  imported_specs:(string * Ears.Ast.spec) list -> Ears.Ast.spec -> Ears.Finding.finding list
(** An [unsound-set-status] error for each event rule that forces a child into a state whose
    state-driven invariants read the child's fields, naming the rule and those invariants; except
    the child's declared initial state, when some field values make a valid initial state of the
    child (creating a child is sound). [imported_specs] maps import aliases to parsed specs; a child
    without one is not checked. *)
