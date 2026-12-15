(** Vacuity: rules that are satisfied, or never used, for no good reason. A safety rule that holds
    only because what it is about never happens protects nothing, and a transition that no path can
    take is a mistake or dead code; both look fine to every other check.

    - [vacuous-rule]: a transition rule whose guard can hold under the invariants (else it is a
      [dead-transition]) but holds in no reachable state;
    - [vacuous-invariant]: an invariant written [not A or C] (or [status != S or C], or [While in S]
      with such a predicate) whose antecedent [A] holds in no reachable state;
    - [vacuous-temporal]: a temporal rule whose trigger never occurs ([P] of [After P, ...], [Q] of
      [The system shall Q only after P]).

    Each candidate is first searched for with bounded model checking (one path that uses it settles
    it, and the caller runs that search with its own); only those no path reaches go to Spacer, and
    only a proof is a finding, a warning: a bounded search alone is not decisive.

    Policy against noise: reject and ignore rules are never candidates (refusing an input that
    cannot arrive is a deliberate safety net, and costs nothing); and a candidate that can only be
    about states lint already reports as [unreachable-state] is not reported again. *)

type candidate

val candidates : Smt.Transition_system.t -> dead:string list -> candidate list
(** The candidates of the spec of the transition system (elaborated), in rule order; [dead] are the
    rules [dead-transition] already reports. *)

val rule_id : candidate -> string
(** The ID of the rule the candidate is about. *)

val target : 'a -> candidate -> 'a Smt.Bmc.target
(** A path that shows the candidate is not vacuous: the guard holds, the antecedent holds or the
    trigger occurs. *)

val settle :
  Smt.Transition_system.t ->
  timeout_ms:int ->
  budget:Smt.Safety.budget ->
  unreachable:string list ->
  explain:(Smt.Chc.bad -> Smt.Chc.certificate -> string option) ->
  candidate list ->
  Ears.Finding.finding list
(** The findings for the candidates that no path within the depth reached ([unreached]): each is
    proved vacuous by Spacer within [timeout_ms] (and what is left of [budget]), or not reported.
    [unreachable] are the states lint reports unreachable. [explain] gives the inductive invariant,
    in spec syntax, that a proof's certificate shows. *)
