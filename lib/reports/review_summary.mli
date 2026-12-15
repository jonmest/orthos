(** Pieces shared by the Markdown and JSON renderings of a review: counts, the summary line, and the
    placement of rules and findings. *)

open Review_model

val plural : int -> string -> string
(** [plural 2 "rule"] is ["2 rules"]. *)

val code : string -> string
(** A Markdown code span. *)

val count_severity : t -> Ears.Finding.severity -> int

(** What a piece of evidence is about. *)
type about = Safety | Obligations | Correlations

val about : Ears.Finding.evidence -> about

val count_levels : t -> about -> Ears.Finding.proof_method list * int list * int
(** For one kind of evidence: the proof methods of those proved, the depths of those checked on
    bounded paths, and how many are violated. *)

val summary_line : t -> string
(** ["53 rules · 9 safety rules proved for all reachable states · 0 errors · 2 warnings"]. *)

val level_text : Ears.Finding.level -> string

val section_of : t -> Ears.Ast.rule -> string option
(** The state a rule is listed under; [None] for rules that fit every state. *)

val gaps : t -> (string * string) list
(** The (state, event) cells with a coverage gap, from the findings. *)

val unreachable : t -> string list
(** The states no path reaches. *)
