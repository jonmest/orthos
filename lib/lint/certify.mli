(** Produce independently checkable SMT-LIB2 proof certificates for a spec's safety rules
    (invariants and forbidden emissions). *)

type rule_status =
  | Proved of {
      how : Ears.Finding.proof_method;
      lemmas : string list;
      obligations : Smt.Smtlib_export.obligation list;
    }
  | Unproved of string

type rule_certificate = { rule_id : string; status : rule_status }
type bundle = { domain : string; spec_hash : string; rules : rule_certificate list }

val certify_spec :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?depth:int ->
  ?proof_timeout_ms:int ->
  ?proof_budget_ms:int ->
  Ears.Ast.spec ->
  (bundle, Ears.Finding.finding list) result
(** [certify_spec spec] lints [spec] and exports standalone SMT-LIB2 induction obligations for every
    proved safety rule (invariant or forbidden emission). Returns [Error findings] when [spec] has
    static/consistency errors that prevent proofs from running. *)
