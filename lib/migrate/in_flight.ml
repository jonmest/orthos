open Ears.Ast
open Smt
module F = Ears.Finding
module P = Ears.Migration_plan
module Mm = Map
module Ts = Transition_system

(* An event rule, flattened *)
type event_rule = { id : string; event : string; guard : expr option; outcome : outcome }

let event_rules (spec : spec) =
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | EventDriven { event; guard; outcome; _ } -> Some { id = r.id; event; guard; outcome }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    spec.rules

let is_reject r = match r.outcome with Reject _ -> true | Transition _ | Ignore _ -> false

let reached = function
  | Bmc.Reached path | Bmc.Reached_reordered { path; _ } -> Some path
  | Bmc.Unreached | Bmc.Gave_up _ -> None

let status_of (state : F.witness) =
  match List.assoc_opt state_field state with
  | Some (F.State s) -> Some s
  | Some (F.Int _ | Bool _ | String _ | Enum _ | Set _ | Map _ | Opaque _) | None -> None

(* The state a path's last step was taken in *)
let last_state (path : F.counterexample) =
  let before =
    match List.rev path.steps with _ :: prev :: _ -> prev.state | [ _ ] | [] -> path.initial
  in
  Option.value (status_of before) ~default:"its state"

(* How the declarations of an event differ: [None] when they agree *)
let signature_change ~old_spec ~new_spec name =
  match (find_signature name old_spec.events, find_signature name new_spec.events) with
  | Some before, Some after when before.sig_params = after.sig_params -> None
  | Some before, Some after ->
      Some
        (Printf.sprintf "the old version declares %s, the new one %s" (string_of_signature before)
           (string_of_signature after))
  | Some before, None ->
      Some
        (Printf.sprintf "the old version declares %s, the new one does not declare it"
           (string_of_signature before))
  | None, (Some _ | None) -> None

(* --- M6: replies outstanding at migration time --- *)

(* What the checks of one reply declaration share *)
type reply_check = {
  map : Mm.t;
  depth : int;
  decl : reply_decl;
  emitters : string list;  (** the old rules that emit the request *)
  states : string list;  (** the old states entities wait in *)
  new_rules : event_rule list;
  trigger : Symbolic.state -> Ts.step -> Z3.Expr.expr;  (** the old step emits the request *)
  emitting : F.counterexample option Lazy.t;  (** an old path on which the request is emitted *)
}

let any rc = Z3.Boolean.mk_or (Mm.context rc.map)

let no_reply rc ts _ e =
  Z3.Boolean.mk_not (Mm.context rc.map)
    (any rc
       (List.filter_map
          (fun r -> if List.mem r (Ts.events ts) then Some (Ts.event_is ts e r) else None)
          rc.decl.reply_events))

let emitted_by rc reply =
  Printf.sprintf "%s, a reply to %s (emitted by %s)" reply rc.decl.request
    (String.concat ", " rc.emitters)

(* The reply arrives at the new version and is rejected or unhandled *)
let bad rc st e reply =
  let n_ts = Mm.new_ts rc.map in
  Z3.Boolean.mk_and (Mm.context rc.map)
    [
      Ts.event_is n_ts e reply;
      any rc
        (Ts.unhandled n_ts st e
        :: List.filter_map
             (fun r ->
               if r.event = reply && is_reject r then Some (Ts.fires n_ts st e r.id) else None)
             rc.new_rules);
    ]

(* Replies whose signature changed *)
let reply_mismatches rc mismatched =
  List.map
    (fun (reply, change) ->
      F.make ?counterexample:(Lazy.force rc.emitting) ~event:reply F.Error F.MigrationReplyMismatch
        rc.emitters
        (Printf.sprintf
           "%s, can be outstanding when the migration runs: old code leaves entities waiting for \
            it in %s%s. But %s, so the reply the other side sends under the old contract does not \
            fit the new version; keep the reply's old signature (add a new event for the new \
            data), or drain the outstanding requests before migrating"
           (emitted_by rc reply) (String.concat ", " rc.states)
           (match Lazy.force rc.emitting with
           | Some _ -> " (counterexample below: the old spec emits it)"
           | None -> "")
           change))
    mismatched

(* A reply no rule of the new version handles is unhandled wherever it arrives *)
let reply_never_handled rc never =
  List.map
    (fun reply ->
      F.make ?counterexample:(Lazy.force rc.emitting) ~event:reply F.Error F.MigrationUnhandledReply
        rc.emitters
        (Printf.sprintf
           "%s, can be outstanding when the migration runs (old code leaves entities waiting for \
            it in %s), and no rule of the new version handles it, so migrated entities go on \
            waiting for a reply that has already come; handle it in the new version"
           (emitted_by rc reply) (String.concat ", " rc.states)))
    never

(* Bounded model checking, per clause: the paths through it *)
let reply_paths rc clauses handled =
  let n = Mm.new_sym rc.map in
  let o_ts = Mm.old_ts rc.map and n_ts = Mm.new_ts rc.map in
  if rc.depth <= 0 || handled = [] then []
  else
    List.concat_map
      (fun (c : P.clause) ->
        let from =
          Mm.continue_from rc.map ~clauses:[ c ]
            ~since:(rc.trigger, no_reply rc o_ts)
            ~depth:rc.depth
            ~assumed:(fun _ -> [])
            ~admitted:(Mm.valid n) ()
        in
        List.filter_map
          (fun (reply, outcome, origin) ->
            match (reached outcome, origin) with
            | Some path, Some (origin : Mm.origin) -> Some (c, reply, path, origin)
            | Some _, None | None, _ -> None)
          (Bmc.search_reading from.searched ~depth:rc.depth
             ~read:(fun _ model _ -> from.origin model)
             (List.map
                (fun reply ->
                  Bmc.From_start (reply, no_reply rc n_ts, fun st e -> bad rc st e reply))
                handled)))
      clauses

let reply_on_path rc paths =
  List.map
    (fun ((c : P.clause), reply, path, (origin : Mm.origin)) ->
      let what =
        match List.rev path.F.steps with
        | { outcome = Rejected rule; _ } :: _ -> "rejects it (" ^ rule ^ ")"
        | { outcome = Unhandled | Transitioned _ | Ignored _; _ } :: _ | [] -> "leaves it unhandled"
      in
      F.make ~witness:origin.fields ~counterexample:(Mm.through origin.path c path) ?line:c.line
        ~state:c.source ~event:reply F.Error F.MigrationUnhandledReply (c.id :: rc.emitters)
        (Printf.sprintf
           "%s, is outstanding when %s migrates the entity from %s to %s, and the new version %s \
            in %s, so the entity goes on waiting for a reply that has already come (counterexample \
            below: the old spec's path that emits %s, the migration, then the reply); handle %s in \
            %s, or migrate waiting entities to a state that does"
           (emitted_by rc reply) c.id c.source c.target what (last_state path) rc.decl.request reply
           (last_state path)))
    paths

(* Right after the migration, over the states the invariants allow: a warning where no path
   within the depth exists *)
let reply_unproved rc clauses handled paths =
  let o = Mm.old_sym rc.map and n = Mm.new_sym rc.map in
  let n_ts = Mm.new_ts rc.map in
  let origin = Symbolic.fresh_state o ~tag:"m6" in
  let e = Ts.fresh_step n_ts ~tag:"m6" in
  List.concat_map
    (fun (c : P.clause) ->
      let m, ensures = Mm.migrated rc.map origin ~tag:("m6:" ^ c.id) c in
      List.filter_map
        (fun reply ->
          if List.exists (fun (c', r, _, _) -> (c' : P.clause).id = c.id && r = reply) paths then
            None
          else
            let constraints =
              Mm.valid o origin
              @ [ Mm.fires rc.map origin c ]
              @ ensures @ Mm.valid n m
              @ [ Ts.well_formed n_ts e; bad rc m e reply ]
            in
            match Minimal.model n constraints ~shown:(Symbolic.terms origin) with
            | None -> None
            | Some model ->
                Some
                  (F.make ~witness:(Mm.read_old rc.map model origin) ?line:c.line ~state:c.source
                     ~event:reply F.Warning F.MigrationUnhandledReply (c.id :: rc.emitters)
                     (Printf.sprintf
                        "%s, can be outstanding in %s, and right after %s migrates such an entity \
                         to %s, the new version rejects the reply or leaves it unhandled there \
                         (the witness is an old entity that satisfies the old invariants); no path \
                         of the old spec within %s reaches it with the reply outstanding; handle \
                         %s in %s"
                        (emitted_by rc reply) c.source c.id c.target (Triage.steps rc.depth) reply
                        c.target)))
        handled)
    clauses

(* The findings for one reply whose request old code can leave outstanding in [waiting] *)
let reply_decl_findings map ~depth (decl : reply_decl) waiting =
  let o = Mm.old_sym map and n = Mm.new_sym map in
  let old_spec = Symbolic.spec o and new_spec = Symbolic.spec n in
  let o_ts = Mm.old_ts map and n_ts = Mm.new_ts map in
  let emitters =
    List.sort_uniq compare
      (List.concat_map (fun (_, rs) -> List.map (fun (r : rule) -> r.id) rs) waiting)
  in
  let states = List.map fst waiting in
  let trigger st e =
    Z3.Boolean.mk_or (Mm.context map) (List.map (fun id -> Ts.fires o_ts st e id) emitters)
  in
  let emitting =
    lazy
      (if depth <= 0 then None
       else
         match Bmc.search o_ts ~depth [ Bmc.At_step ((), trigger) ] with
         | [ ((), outcome) ] -> reached outcome
         | [] | _ :: _ :: _ -> None)
  in
  let rc =
    { map; depth; decl; emitters; states; new_rules = event_rules new_spec; trigger; emitting }
  in
  let mismatched, checked =
    List.partition_map
      (fun reply ->
        match signature_change ~old_spec ~new_spec reply with
        | Some change -> Left (reply, change)
        | None -> Right reply)
      decl.reply_events
  in
  let mismatches = reply_mismatches rc mismatched in
  let never, handled = List.partition (fun r -> not (List.mem r (Ts.events n_ts))) checked in
  let never_handled = reply_never_handled rc never in
  let clauses = List.concat_map (fun state -> P.clauses_of (Mm.plan map) state) states in
  let paths = reply_paths rc clauses handled in
  let on_path = reply_on_path rc paths in
  let unproved = reply_unproved rc clauses handled paths in
  mismatches @ never_handled @ on_path @ unproved

let replies map ~depth =
  let old_cx = Mm.one_step map `Old ~depth () in
  List.concat_map
    (fun (decl : reply_decl) ->
      match Lint.Replies.waiting old_cx decl with
      | [] -> []
      | waiting -> reply_decl_findings map ~depth decl waiting)
    (Symbolic.spec (Mm.old_sym map)).replies

(* --- M7: events during the rollout --- *)

(* What a step does with an event in a state; a transition with the
   state it leads to *)
type handling = Moves of string | Rejects | Ignores | Unhandled

let handling_of ~state = function
  | Transition { target = Goto next; _ } -> Moves next
  | Transition { target = Stay; _ } -> Moves state
  | Reject _ -> Rejects
  | Ignore _ -> Ignores

let describe = function
  | Moves s -> "moves to " ^ s
  | Rejects -> "rejects it"
  | Ignores -> "ignores it"
  | Unhandled -> "leaves it unhandled"

let kind_index = function Moves _ -> 0 | Rejects -> 1 | Ignores -> 2 | Unhandled -> 3

(* The ways a version can handle the event in the state: the rules whose
   guard can hold there, and unhandled *)
let branches ts spec st e ~state ~event =
  if not (List.mem event (Ts.events ts)) then
    [ (Unhandled, None, Z3.Boolean.mk_true (Symbolic.context (Ts.symbolic ts))) ]
  else
    List.filter_map
      (fun r ->
        if r.event = event && List.mem state (guard_states spec r.guard) then
          Some (handling_of ~state r.outcome, Some r.id, Ts.fires ts st e r.id)
        else None)
      (event_rules spec)
    @ [ (Unhandled, None, Ts.unhandled ts st e) ]

(* Events both versions declare differently: an old path that accepts each, and the findings *)
let event_mismatches map ~depth mismatched =
  let o_ts = Mm.old_ts map in
  let ctx = Mm.context map in
  let accepting =
    if depth <= 0 || mismatched = [] then []
    else
      Bmc.search o_ts ~depth
        (List.map
           (fun (event, _) ->
             Bmc.At_step
               ( event,
                 fun st e ->
                   Z3.Boolean.mk_and ctx
                     [ Ts.event_is o_ts e event; Z3.Boolean.mk_not ctx (Ts.unhandled o_ts st e) ] ))
           mismatched)
  in
  List.map
    (fun (event, change) ->
      let counterexample = Option.bind (List.assoc_opt event accepting) reached in
      F.make ?counterexample ~event F.Error F.MigrationEventMismatch []
        (Printf.sprintf
           "%s is an event the old version handles%s, and senders on the old contract keep sending \
            it during the rollout. But %s; keep the old signature (add a new event for the new \
            data), or move every sender to the new contract first"
           event
           (match counterexample with
           | Some _ -> " (counterexample below: the old spec accepts it)"
           | None -> "")
           change))
    mismatched

(* One old entity and its migration by one clause, with a step of each version on the same event *)
type rollout = {
  map : Mm.t;
  clause : P.clause;
  origin : Symbolic.state;
  migrated : Symbolic.state;
  e_old : Ts.step;
  e_new : Ts.step;
}

(* The pairs of ways the versions handle the event that differ, each with the formula for it *)
let differing_pairs ro event =
  let map = ro.map in
  let o = Mm.old_sym map and n = Mm.new_sym map in
  let o_ts = Mm.old_ts map and n_ts = Mm.new_ts map in
  let ctx = Mm.context map in
  let c = ro.clause in
  List.concat_map
    (fun (before, before_rule, f_old) ->
      List.filter_map
        (fun (after, after_rule, f_new) ->
          (* Two transitions differ when the old target does not migrate to the new one *)
          let differ =
            match (before, before_rule, after) with
            | Moves _, Some rule, Moves target ->
                Some
                  (Z3.Boolean.mk_not ctx
                     (Z3.Boolean.mk_eq ctx (Symbolic.state_value n target)
                        (Mm.mapped_status map (Ts.post o_ts ro.origin ro.e_old rule))))
            | ( (Moves _ | Rejects | Ignores | Unhandled),
                (Some _ | None),
                (Moves _ | Rejects | Ignores | Unhandled) ) ->
                if kind_index before = kind_index after then None else Some (Z3.Boolean.mk_true ctx)
          in
          Option.map
            (fun d ->
              ((before, before_rule, after, after_rule), Z3.Boolean.mk_and ctx [ f_old; f_new; d ]))
            differ)
        (branches n_ts (Symbolic.spec n) ro.migrated ro.e_new ~state:c.target ~event))
    (branches o_ts (Symbolic.spec o) ro.origin ro.e_old ~state:c.source ~event)

(* The finding for one differing pair, from a model of the old entity and the event *)
let event_changed ro event ~params model (before, before_rule, after, after_rule) =
  let map = ro.map in
  let o_ts = Mm.old_ts map in
  let c = ro.clause in
  (* Where the clauses take the old target, when it is not a state of the same name *)
  let migrated_to =
    match (before, before_rule) with
    | Moves s, Some r -> (
        match Mm.clause_in map model (Ts.post o_ts ro.origin ro.e_old r) with
        | Some c' when c'.target <> s -> Printf.sprintf ", which %s migrates to %s" c'.id c'.target
        | Some _ -> ""
        | None -> ", which no clause migrates")
    | (Moves _ | Rejects | Ignores | Unhandled), (Some _ | None) -> ""
  in
  let witness =
    Mm.read_old map model ro.origin
    @ List.map (fun (p, ty, z) -> (p, Symbolic.read_value (Mm.old_sym map) model ty z)) params
  in
  let rule = function Some r -> " (" ^ r ^ ")" | None -> "" in
  F.make ~witness ?line:c.line ~state:c.source ~event F.Note F.MigrationEventChanged
    (c.id :: List.filter_map Fun.id [ before_rule; after_rule ])
    (Printf.sprintf
       "during the rollout, %s is handled differently by an old entity in %s and by the entity %s \
        migrates it to in %s: the old version %s%s%s, the new one %s%s"
       event c.source c.id c.target (describe before) (rule before_rule) migrated_to
       (describe after) (rule after_rule))

(* The notes for one event that one clause makes behave differently: one per distinct pair *)
let event_changes ro ~base event =
  let map = ro.map in
  let n = Mm.new_sym map in
  let o_ts = Mm.old_ts map and n_ts = Mm.new_ts map in
  let ctx = Mm.context map in
  let on ts e =
    if List.mem event (Ts.events ts) then [ Ts.well_formed ts e; Ts.event_is ts e event ] else []
  in
  let context = base @ on o_ts ro.e_old @ on n_ts ro.e_new in
  let pairs = differing_pairs ro event in
  let params =
    match find_signature event (Symbolic.spec (Mm.old_sym map)).events with
    | Some sg ->
        let bound =
          if List.mem event (Ts.events o_ts) then Ts.params_of ro.e_old event
          else Ts.params_of ro.e_new event
        in
        List.map (fun (p, ty) -> (p, ty, List.assoc p bound)) sg.sig_params
    | None -> []
  in
  let shown = Symbolic.terms ro.origin @ List.map (fun (_, _, z) -> z) params in
  match pairs with
  | [] -> []
  | _ -> (
      match Minimal.model n (context @ [ Z3.Boolean.mk_or ctx (List.map snd pairs) ]) ~shown:[] with
      | None -> []
      | Some _ ->
          List.fold_left
            (fun acc (pair, both) ->
              if List.exists (fun (p, _) -> p = pair) acc then acc
              else
                match Minimal.model n (context @ [ both ]) ~shown with
                | None -> acc
                | Some model -> acc @ [ (pair, event_changed ro event ~params model pair) ])
            [] pairs
          |> List.map snd)

let events map ~depth ~replies_checked =
  let o = Mm.old_sym map and n = Mm.new_sym map in
  let old_spec = Symbolic.spec o and new_spec = Symbolic.spec n in
  let o_ts = Mm.old_ts map and n_ts = Mm.new_ts map in
  let handled_old = List.filter (fun e -> not (List.mem e replies_checked)) (Ts.events o_ts) in
  let mismatched, same =
    List.partition_map
      (fun event ->
        match signature_change ~old_spec ~new_spec event with
        | Some change -> Left (event, change)
        | None -> Right event)
      handled_old
  in
  let mismatches = event_mismatches map ~depth mismatched in
  (* The events both versions declare alike, and some version handles *)
  let compared =
    List.sort_uniq compare
      (same
      @ List.filter
          (fun e ->
            (not (List.mem e replies_checked))
            && Option.is_some (find_signature e old_spec.events)
            && signature_change ~old_spec ~new_spec e = None)
          (Ts.events n_ts))
  in
  let origin = Symbolic.fresh_state o ~tag:"m7" in
  let e_old = Ts.fresh_step o_ts ~tag:"m7" and e_new = Ts.fresh_step n_ts ~tag:"m7" in
  let changes =
    List.concat_map
      (fun (c : P.clause) ->
        let m, ensures = Mm.migrated map origin ~tag:("m7:" ^ c.id) c in
        let base = Mm.valid o origin @ [ Mm.fires map origin c ] @ ensures @ Mm.valid n m in
        let ro = { map; clause = c; origin; migrated = m; e_old; e_new } in
        List.concat_map (event_changes ro ~base) compared)
      (Mm.plan map).clauses
  in
  mismatches @ changes

let check map ~depth =
  let old_spec = Symbolic.spec (Mm.old_sym map) in
  let old_cx = Mm.one_step map `Old ~depth () in
  (* The replies M6 covers: those to commands old code can leave outstanding *)
  let replies_checked =
    List.concat_map
      (fun (decl : reply_decl) ->
        match Lint.Replies.waiting old_cx decl with [] -> [] | _ :: _ -> decl.reply_events)
      old_spec.replies
  in
  replies map ~depth @ events map ~depth ~replies_checked
