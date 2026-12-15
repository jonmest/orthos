open Ears
module Ts = Smt.Transition_system
module Sym = Smt.Symbolic
module Bmc = Smt.Bmc

type behaviour = {
  outcome : Finding.step_outcome;
  commands : Finding.emitted list;
  state : Finding.witness;
}

type result =
  | Differs of { path : Finding.counterexample; other : behaviour }
  | Same_within of int
  | Same
  | Gave_up of string

(* What a branch does, as far as telling two versions apart goes *)
type kind = Moves | Rejects of string | Ignores | Unhandled

let kind_of (b : Ts.branch) =
  match b.rule with
  | Some { kind = EventDriven { outcome = Transition _; _ }; _ } -> Moves
  | Some { kind = EventDriven { outcome = Reject reason; _ }; _ } -> Rejects reason
  | Some { kind = EventDriven { outcome = Ignore _; _ }; _ } -> Ignores
  | None -> Unhandled
  | Some { kind = Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _; _ } ->
      invalid_arg "Distinguish.kind_of: a branch is an event rule or no rule"

let event_of (b : Ts.branch) =
  match b.rule with
  | Some { kind = EventDriven { event; _ }; _ } -> Some event
  | Some { kind = Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _; _ } | None -> None

(* Two branches can fire together only for the same event; an unhandled
   step can go with any *)
let compatible a b =
  match (event_of a, event_of b) with Some x, Some y -> x = y | None, _ | _, None -> true

let rule_id (b : Ts.branch) = Option.map (fun (r : Ast.rule) -> r.id) b.rule

(* The commands a branch emits, in order *)
let emitted ts s e (b : Ts.branch) =
  match rule_id b with
  | None -> []
  | Some id -> List.filter (fun (em : Ts.emission) -> em.rule_id = id) (Ts.emissions ts s e)

(* The two transitions end in other states or emit other commands *)
let moves_apart ctx sym (a_ts, a) (b_ts, b) s e =
  let ea = emitted a_ts s e a and eb = emitted b_ts s e b in
  let names = List.map (fun (em : Ts.emission) -> em.command) in
  let other_state = Z3.Boolean.mk_not ctx (Sym.equal sym a.Ts.post b.Ts.post) in
  if names ea <> names eb then Z3.Boolean.mk_true ctx
  else
    Z3.Boolean.mk_or ctx
      (other_state
      :: List.concat
           (List.map2
              (fun (x : Ts.emission) (y : Ts.emission) ->
                List.map2
                  (fun u v -> Z3.Boolean.mk_not ctx (Z3.Boolean.mk_eq ctx u v))
                  x.args y.args)
              ea eb))

let apart ctx sym (a_ts, a) (b_ts, b) s e =
  match (kind_of a, kind_of b) with
  | Moves, Moves -> moves_apart ctx sym (a_ts, a) (b_ts, b) s e
  | Rejects x, Rejects y -> Z3.Boolean.mk_val ctx (x <> y)
  | Ignores, Ignores | Unhandled, Unhandled -> Z3.Boolean.mk_false ctx
  | (Moves | Rejects _ | Ignores | Unhandled), _ -> Z3.Boolean.mk_true ctx

(* The step from [s] is taken differently by the two systems *)
let differ ctx sym spec_ts other_ts s e =
  let pairs =
    List.concat_map
      (fun a ->
        List.filter_map
          (fun b -> if compatible a b then Some (a, b) else None)
          (Ts.branches other_ts s e))
      (Ts.branches spec_ts s e)
  in
  Z3.Boolean.mk_or ctx
    (List.map
       (fun ((a : Ts.branch), (b : Ts.branch)) ->
         Z3.Boolean.mk_and ctx [ a.fires; b.fires; apart ctx sym (spec_ts, a) (other_ts, b) s e ])
       pairs)

let behaviour_of (path : Finding.counterexample) =
  match List.rev path.steps with
  | [ (step : Finding.step) ] ->
      { outcome = step.outcome; commands = step.commands; state = step.state }
  | [] | _ :: _ :: _ ->
      invalid_arg "Distinguish.behaviour_of: a path read over one step has one step"

(* No reachable step is taken differently: strengthening, then Spacer *)
let proved_same ~proof_timeout_ms spec_ts other_ts =
  proof_timeout_ms > 0
  &&
  let sym = Ts.symbolic spec_ts in
  let ctx = Sym.context sym in
  match
    Smt.Safety.settle spec_ts ~depth:0 ~timeout_ms:proof_timeout_ms
      ~budget:(Smt.Safety.budget proof_timeout_ms)
      ~candidates:(Lemmas.candidates spec_ts ~monitors:[])
      ~read:(fun _ _ _ -> ())
      [ ((), Smt.Chc.Bad_step (differ ctx sym spec_ts other_ts)) ]
  with
  | [ (_, Proved _) ] -> true
  | [ (_, (Violated _ | Bounded _)) ] | [] | _ :: _ :: _ -> false

let first_difference ?(imported_specs = []) ?(budget_ms = 2000) ?(proof_timeout_ms = 1000) ~depth
    spec ~other =
  let sym = Sym.create ~imported_specs spec in
  let ctx = Sym.context sym in
  let spec_ts = Ts.create sym in
  let other_ts = Ts.with_rules spec_ts other in
  (* The step target's condition also gives the state after the other
     version's step fresh constants; the reading finds them again by the
     pre-state it was checked in, to show what the other version does *)
  let afters = ref [] in
  let condition s e =
    let after = Sym.fresh_state sym ~tag:(Printf.sprintf "other%d" (List.length !afters)) in
    afters := (s, e, after) :: !afters;
    Z3.Boolean.mk_and ctx [ differ ctx sym spec_ts other_ts s e; Ts.trans other_ts s e after ]
  in
  let read () model pre =
    List.find_map
      (fun (s, e, after) ->
        if Z3.Expr.equal (Sym.status s) (Sym.status pre) then
          Some (behaviour_of (Ts.read_path other_ts model ~states:[ s; after ] ~steps:[ e ]))
        else None)
      !afters
  in
  let outcomes, completed =
    Bmc.search_reading_bounded ~budget_ms spec_ts ~depth ~read [ Bmc.At_step ((), condition) ]
  in
  match outcomes with
  | [ ((), Bmc.Reached path, Some (Some other)) ] -> Differs { path; other }
  | [ ((), Bmc.Gave_up why, _) ] -> Gave_up why
  | [ ((), Bmc.Unreached, _) ] ->
      if completed = 0 then Gave_up "the budget ran out before one step was searched"
      else if proved_same ~proof_timeout_ms spec_ts other_ts then Same
      else Same_within completed
  | [ ((), (Bmc.Reached _ | Bmc.Reached_reordered _), _) ] ->
      invalid_arg "Distinguish.first_difference: a reached step target has its reading"
  | [] | _ :: _ :: _ -> invalid_arg "Distinguish.first_difference: one target has one outcome"
