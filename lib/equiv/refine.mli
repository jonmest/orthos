(** [orthos diff --require refines] (PROOF-02): one-way step-wise refinement checking between an
    abstract/old spec and a concrete/new spec.

    Proves that every behaviour of [new_spec] is permitted by [old_spec] (trace inclusion):
    + {b Initial refinement}: every valid initial state of [new_spec] is a valid initial state of
      [old_spec].
    + {b Invariant refinement}: every stated invariant of [old_spec] holds on [new_spec]'s inductive
      basis [A_new].
    + {b Step simulation}: for every state in [A_new] and every event [e] of [new_spec], every
      transition of [new_spec] either matches a transition of [old_spec] on [e] (same post-state on
      shared fields and status, same old-declared commands and arguments) or, when [allow_stutter]
      is true, stutters (leaves the old-visible state unchanged and emits no old-declared commands).

    Unlike {!Spec_equiv.check}, [new_spec] may narrow guards, strengthen invariants, narrow initial
    states, or add stuttering internal steps. Any violation produces a concrete witness. *)

type violation = {
  obligation : string;
  event : string option;
  message : string;
  witness : Ears.Finding.witness option;
}

type t = { refines : bool; basis : string list; violations : violation list }

val check :
  ?old_imports:(string * Ears.Ast.spec) list ->
  ?new_imports:(string * Ears.Ast.spec) list ->
  ?allow_stutter:bool ->
  Ears.Ast.spec ->
  Ears.Ast.spec ->
  t

val to_text : old_file:string -> new_file:string -> t -> string
