open Smt
module Ts = Transition_system

(* Lemmas to try before Spacer: the invariants, that a state is not
   entered, and, for a temporal rule's monitor, that it is closed or that
   the status is not some state while it is open. Those inductive together
   often settle a question at once, pure functions or not. *)
let candidates ?(templates = false) system ~monitors =
  let sym = Ts.symbolic system in
  let spec = Symbolic.spec sym in
  let ctx = Symbolic.context sym in
  let not_in st s = Z3.Boolean.mk_not ctx (Symbolic.in_state sym st s) in
  let others = List.filter (fun s -> s <> spec.initial.init_state) spec.states in
  let invariant_ids =
    List.map fst (Symbolic.invariants sym (Symbolic.fresh_state sym ~tag:"ids"))
  in
  List.map (fun id st -> List.assoc id (Symbolic.invariants sym st)) invariant_ids
  @ List.map (fun s st -> not_in st s) others
  @ List.concat_map
      (fun id ->
        (fun st -> Z3.Boolean.mk_not ctx (Symbolic.monitor st id))
        :: List.map
             (fun s st -> Z3.Boolean.mk_implies ctx (Symbolic.monitor st id) (not_in st s))
             spec.states)
      monitors
  @ if templates then Facts.lemma_candidates sym else []
