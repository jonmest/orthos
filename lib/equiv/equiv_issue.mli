(** What an equivalence check reports. *)

(** The file a finding's line refers to: a spec, or the map file. *)
type side = Old | New | Map_file

type issue = { side : side; finding : Ears.Finding.finding }
type t = { issues : issue list; basis : string list; excluded : string list; skipped : bool }

val equivalent : t -> bool

val line_of : Ears.Ast.spec -> string -> int option
(** The line of the rule with this id. *)

val issue :
  ?line:int ->
  ?witness:Ears.Finding.witness ->
  ?state:string ->
  ?event:string ->
  side:side ->
  Ears.Finding.kind ->
  string list ->
  ('a, unit, string, issue) format4 ->
  'a
(** An error issue with a formatted message. *)

val distinct : 'a list -> 'a list
(** Without duplicates, in first-occurrence order. *)
