(** What a review is built from: the spec, lint's results and the per-rule entries. The Markdown and
    JSON renderings read this model. *)

open Ears.Ast
module Finding = Ears.Finding

(* What the review has to say about a transition rule's example *)
type example =
  | Not_computed  (** lint did not run to the end *)
  | Cannot_fire  (** no state and params make the rule fire *)
  | Example of Smt.Example.t

type entry = {
  rule : rule;
  text : string;  (** the rule as written in the spec file *)
  locked : bool;  (** a human locked the rule ({!Lock}) *)
  level : Finding.level option;  (** how strongly a safety rule is established *)
  suggestion : Finding.suggestion option;
      (** the inductive invariant a Spacer proof of the rule needed *)
  example : example option;  (** for a transition rule *)
}

type migration_info = {
  plan : Ears.Migration_plan.t;
  findings : Finding.finding list;
  checked : Migrate.result option;
}

type t = {
  spec : spec;
  depth : int;
  findings : Finding.finding list;
  evidence : Finding.evidence list option;
  entries : entry list;  (** in rule order *)
  migration : migration_info option;
  trust_points : Lint.Fmea.row list;
      (** what breaks when one pure function breaks its contract; none when lint did not run to the
          end or no function declares an ensures *)
}

val source_text : string array -> id:string -> line:int -> string
(** The rule with this ID on this line of the source lines, as the author wrote it, on one line and
    without its ID: from its line to a blank line, a comment or the next rule. *)

val fmea_depth : int -> int
(** The depth the trust-point analysis searches to, given lint's: no deeper than either. *)

val build :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?locked:string list ->
  ?migration:migration_info ->
  depth:int ->
  source:string ->
  findings:Finding.finding list ->
  evidence:Finding.evidence list option ->
  Ears.Ast.spec ->
  t
(** See {!Review.build}. *)
