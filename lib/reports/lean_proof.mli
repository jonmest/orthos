(** Lean 4 proof export (Tier 2B) for the decidable core of [.orthos] specs. Emits a self-contained
    [.lean] file (no Mathlib required; uses standard Lean 4 [Init] + [omega]) with [Status],
    [State], [Event], [init], per-rule transition predicates [step_<RULE_ID>], per-branch
    consecution theorems [step_<RULE_ID>_preserves_inv], composed [step_preserves_inv], and
    forbidden-emission safety theorems. *)

val generate : Ears.Ast.spec -> (string, string) result
(** [generate spec] translates [spec] into a self-contained Lean 4 proof module. Returns
    [Error reason] when [spec] uses constructs outside the decidable Lean 4 core (sets, maps,
    sub-machine refs, or uninterpreted pure functions). *)

val validate_structure : string -> (unit, string) result
(** Lightweight structural check on generated Lean 4 source (balanced delimiters and matching
    namespace/end). *)
