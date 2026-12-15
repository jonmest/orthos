val occurrence_name : Ast_core.occurrence -> string

val string_of_occurrences : verb:bool -> Ast_core.occurrence list -> string
(** Occurrences as rule text: a [verb] phrase ("enter A or B or emit C") or the noun phrase of a
    trigger ("A or C is emitted"), where a bare name is a state or an event *)

val doing : Ast_core.occurrence list -> string
(** Occurrences in messages: "entering S or accepting E or emitting C" *)

val string_of_pattern : Ast_core.pattern -> string
(** The sentence of a temporal rule, after its ID, without the final dot *)

val pattern_occurrences : Ast_core.pattern -> Ast_core.occurrence list
(** Every occurrence a pattern names *)

val temporal_rules : Ast_core.spec -> (string * Ast_core.pattern) list
(** The temporal rules of a spec, in rule order *)

val contracts_assumed : Ast_core.spec -> Ast_core.rule -> string list
(** The pure functions whose contracts a proof of the safety rule assumes: those it calls itself,
    and those an event rule calls where it changes what the rule reads, in its guard or in the
    update of a field the rule reads (or of what those read, and so on). A forbidden emission or a
    temporal rule is about which rules fire: it assumes every contract an event rule's guard or
    update relies on. None for an event rule, which is not proved. *)

val contracts_phrase : string list -> string
(** "refund's contract", "the contracts of refund and fee" *)

val is_safety_rule : Ast_core.rule -> bool
(** A safety rule: what lint establishes with evidence (an invariant, a forbidden emission or a
    temporal rule), as opposed to an event rule *)

val fresh_rule_ids : Ast_core.spec -> int -> string list
(** [n] fresh rule IDs for rules a tool suggests, in the spec's style: the prefix most of its rules
    use and numbers after its highest *)
