(** The modular layout of a core: [types.ts], [core.ts], [codec.ts] and [index.ts]. *)

val files :
  mode:Ts_syntax.mode ->
  header:Layout.t ->
  migrations:Migration_chain.hop list ->
  model:Model.Ir.model ->
  (string * string) list
(** The files by name, each behind [header]. *)
