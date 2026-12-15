(** The review document of a spec ([orthos doc --as review]): what a human reviewer signs off on. It
    states the spec's intent, not its implementation: the findings and how strongly the safety rules
    are established, every rule as written with one concrete example, the state x event table and
    the lifecycle diagram. *)

type t

type migration_info = {
  plan : Ears.Migration_plan.t;
  findings : Ears.Finding.finding list;
  checked : Migrate.result option;
}
(** Optional migration check results to include in the review page. *)

val build :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?locked:string list ->
  ?migration:migration_info ->
  depth:int ->
  source:string ->
  findings:Ears.Finding.finding list ->
  evidence:Ears.Finding.evidence list option ->
  Ears.Ast.spec ->
  t
(** [build ~depth ~source ~findings ~evidence spec]: [findings] and [evidence] are lint's (searched
    to [depth] steps), [source] the text of the spec file, from which the rules are quoted. Examples
    are computed here with Z3, unless [evidence] is [None]: the checks did not run to the end, so
    there is nothing sound to exemplify; so is the trust-point impact of each pure function with an
    [ensures] ({!Lint.Fmea}), which searches no deeper than [depth]. [imported_specs] maps import
    aliases to parsed specs. [locked] lists the IDs of the rules a human locked ({!Lock}); they are
    marked 🔒. *)

val to_markdown : t -> string
(** The Markdown document, ready to paste into a pull request comment: header with a one-line
    evidence summary, findings (notes folded away), pure functions and the trust-point impact table
    (which safety rules break, with a path, when one contract is violated, and which hold
    independently), rules by state with examples, the state x event table, the lifecycle diagram. *)

val path_text : Ears.Finding.counterexample -> string
(** A path on one line, by status: ["Created → Fund(amount = 100) [ESC-11] → Funded"]. *)

val version : int
(** The schema version of {!to_json}; changes to the shape bump it, adding fields does not. *)

val to_json : file:string -> t -> Yojson.Safe.t
(** The same content as structured data: summary, findings, rules with their evidence and examples,
    the trust-point impact ([trust_points]), the table and the diagram. [file] is the spec's path.
*)
