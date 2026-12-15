(** Static consistency checks of a spec with Z3. *)

type result = { findings : Ears.Finding.finding list; evidence : Ears.Finding.evidence list option }
(** What {!lint} established: the findings, and the strongest evidence for each invariant and
    forbidden emission, in rule order: proved for every reachable state, violated on a path, or else
    free of violations on paths of up to the depth (0: one step). A rule is proved inductively when
    it is in the largest inductive set of invariants, or (a forbidden emission) that set implies it;
    otherwise by Spacer, when Spacer finds an inductive invariant that implies it. No evidence when
    the checks did not run to the end (type errors, contradictory invariants, no valid initial
    state). *)

val default_bmc_budget_ms : int
(** The default time bounded model checking gets, in milliseconds ([0] disables the budget). *)

val default_proof_budget_ms : int
(** The default time Spacer gets for all safety rules together, in milliseconds, so lint stays
    interactive. *)

val lint :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?depth:int ->
  ?bmc_budget_ms:int ->
  ?proof_timeout_ms:int ->
  ?proof_budget_ms:int ->
  Ears.Ast.spec ->
  result
(** Type-check the spec, then (only if that reports no errors) check that the invariants are
    consistent and not redundant, that some field values satisfy the initial declaration and the
    invariants in its state (an error with the unsat core otherwise), that every event rule (reject
    and ignore rules included) can fire, does not overlap another rule's guard, and that together
    the rules cover their inputs; that every transition preserves the invariants and respects
    forbidden emissions; that every declared reply is handled wherever it can arrive ({!Replies});
    and that [set_status] never forces a child into a state it would have to establish
    ({!Set_status}). [imported_specs] maps import aliases to parsed specs.

    The rule checks consider one step from any state that satisfies the invariants. Bounded model
    checking then searches the paths of up to [depth] steps (default {!Bmc.default_depth}; 0
    disables it) from the valid initial states: a finding that some path exhibits keeps its severity
    and gains that path as its counterexample, and one that no path within the depth exhibits
    concerns only states not reached within it, so it drops one severity level (error to warning,
    warning to note; a note that no path exhibits is dropped). Declared states that no path reaches
    are warnings.

    Each safety rule that is then neither proved nor violated goes to Spacer ({!Chc}) for up to
    [proof_timeout_ms] milliseconds (default {!Chc.default_timeout_ms}; 0 disables it). Proved: the
    one-step findings against it concern unreachable states and are dropped, and a
    [suggested-invariant] note shows the inductive invariant the proof needed beyond the spec's
    inductive invariants. Refuted: bounded model checking replays the path Spacer found, however
    long, as an error. Otherwise a note says why it stays bounded. All rules together get at most
    [proof_budget_ms] (default {!default_proof_budget_ms}); once it is spent, the remaining rules
    stay bounded, and one note lists them.

    An invariant that one step can break from a state satisfying every invariant, and that no path
    violates, is also a [non-inductive-invariant] warning: generated [restore] accepts such a
    record. The warning shows it with the step, and the strengthening Spacer found, when it proved
    the invariant, as a rule to paste.

    A [@critical] rule that ends up only bounded is an error, and one proved only assuming
    pure-function contracts a warning ({!Critical}). *)

val check_spec :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?depth:int ->
  ?bmc_budget_ms:int ->
  ?proof_timeout_ms:int ->
  ?proof_budget_ms:int ->
  Ears.Ast.spec ->
  Ears.Finding.finding list
(** The findings of {!lint}. *)

val inductive_basis : ?imported_specs:(string * Ears.Ast.spec) list -> Ears.Ast.spec -> string list
(** The largest set of the spec's stated invariants (by ID, in rule order) that is inductive on its
    own: every transition from a state that satisfies the field types and all of them preserves
    each. With the types, it is an inductive invariant that holds in every record generated
    [restore] accepts, and so in every state the generated core can hold: the basis
    [orthos diff --require equivalent] proves on. When it leaves out a stated invariant, {!lint}
    reports the gap ([non-inductive-invariant]). Z3 giving up leaves an invariant out. The spec is
    type-correct. *)
