(** STD-01: behavioral contract publication: the [x-orthos] extension for OpenAPI 3.1 and AsyncAPI
    3.0, and a TypeScript module a client uses to offer only the actions a state may accept. *)

type format = Openapi | Asyncapi | Client_ts

val format_of_string : string -> (format, string) result

val actions : Ears.Ast.spec -> (string * (string * string list) list) list
(** For each state, in declaration order, the events some rule may accept there (a transition or an
    ignore whose guard can hold in the state, read off its comparisons of [status]), each with those
    rules' IDs. Guards over data and params still decide at runtime; an event not listed is always
    rejected or unhandled in the state. *)

val to_openapi_json :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?lint:Ears.Finding.finding list ->
  Ears.Ast.spec ->
  Yojson.Safe.t
(** With [lint], the spec's lint findings, each at-least-once event says whether a duplicate
    delivery is [proved] harmless, [violated] or [unsettled] (DIST-01). *)

val to_asyncapi_json :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?lint:Ears.Finding.finding list ->
  Ears.Ast.spec ->
  Yojson.Safe.t

val generate :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?lint:Ears.Finding.finding list ->
  format ->
  Ears.Ast.spec ->
  string
