(** The type declarations of a core: its values, state, events, commands and results. *)

val section :
  mode:Ts_syntax.mode -> migrations:Migration_chain.hop list -> model:Model.Ir.model -> Layout.t
