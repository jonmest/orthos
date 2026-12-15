(** TYPE-02: labelled data must not reach an external command that does not allow it. *)

val check_information_flow : Typecheck_env.ctx -> Ast.spec -> unit
