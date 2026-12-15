(** The state of one check run: the product, the findings so far, and the scope a rule's expressions
    are read in. *)

type ctx = { product : Product.t; found : Ears.Finding.finding list ref }

val report :
  ctx ->
  ?severity:Ears.Finding.severity ->
  Ears.Finding.kind ->
  ids:string list ->
  line:int ->
  ('a, unit, string, unit) format4 ->
  'a

(** A shape condition the proof for any number of members needs. *)
type condition = S1 | S3 | S4 | S5 | S6 | S7 | V1

val shape :
  ctx -> ids:string list -> line:int -> condition -> ('a, unit, string, unit) format4 -> 'a

val show : Ears.Ast.expr -> string

type scope = {
  ids : string list;
  line : int;
  params : Ears.System_ast.param list;
  bound : (string * string) list;  (** a member variable and its population *)
  addressed : (string * Ears.Ast.expr) list;
      (** a population and the key of the instance addressed *)
  created : string option;  (** the population whose addressed instance the rule creates *)
  in_body : bool;  (** inside a quantifier: only the member's own context *)
}

val component : ctx -> string -> Product.component option
val is_population : ctx -> string -> bool
val find_param : scope -> string -> Ears.System_ast.param option
val member_alias : ctx -> string -> Product.component option
val definitions_alias : ctx -> string -> bool

val entity : ctx -> scope -> Ears.Ast.expr -> string option
(** The component an instance expression denotes. *)

val parent_of_member : ctx -> scope -> pop:string -> Ears.Ast.expr -> string option
(** For [m.via], where the member variable [m]'s population is a child of [pop] by [via]: the
    component that is the member's parent. *)

val addressed_key : scope -> pop:string -> Ears.Ast.expr -> bool
val not_addressed : ctx -> scope -> string -> unit
