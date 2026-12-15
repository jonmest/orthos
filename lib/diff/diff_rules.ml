open Ears.Ast
open Smt
module Ts = Transition_system
module F = Ears.Finding
open Diff_types
open Diff_query

let find_rule (spec : spec) id = List.find_opt (fun (r : rule) -> r.id = id) spec.rules

(* The rule with this ID in the spec as written; the elaborated spec has
   the same rules *)
let written spec id =
  match find_rule spec id with
  | Some r -> r
  | None -> invalid_arg ("Diff.written: " ^ id ^ " is not a rule of the spec")

type event_rule = { id : string; event : string; guard : expr option; outcome : outcome }

let event_rules (spec : spec) =
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | EventDriven { event; guard; outcome; _ } -> Some { id = r.id; event; guard; outcome }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    spec.rules

(* The names the expressions read that are not params of the event: fields
   (and bare state names, which no witness shows); the status first when
   [status] *)
let fields_read env ?event ~status exprs =
  let params =
    match event with
    | Some event ->
        List.map fst (declared_params (o_spec env) event @ declared_params (n_spec env) event)
    | None -> []
  in
  List.filter
    (fun v -> not (List.mem v params))
    (List.fold_left expr_vars (if status then [ state_field ] else []) exprs)

let on_event env event =
  env.valid @ [ Ts.event_is env.o_ts env.o_e event; Ts.event_is env.n_ts env.n_e event ]

let outcome_of (r : rule) =
  match r.kind with
  | EventDriven { outcome; _ } -> outcome
  | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
      invalid_arg ("Diff.outcome_of: " ^ r.id ^ " is not an event rule")

let updates_of = function Transition { updates; _ } -> updates | Reject _ | Ignore _ -> []
let commands_of = function Transition { commands; _ } -> commands | Reject _ | Ignore _ -> []

let emissions_of ts s e id =
  List.filter (fun (em : Ts.emission) -> em.rule_id = id) (Ts.emissions ts s e)

(* How the effect of [o] (an old rule) changed in [n], over [context] *)
let effects env ~context (o : event_rule) (n : event_rule) =
  let what = Printf.sprintf "the effects of %s and %s" o.id n.id in
  let changes condition = holds env ~what (context @ [ condition ]) in
  let o_written = outcome_of (written env.o_orig o.id)
  and n_written = outcome_of (written env.n_orig n.id) in
  match (o.outcome, n.outcome) with
  | Transition ot, Transition nt ->
      let o_post = Ts.post env.o_ts env.o_s env.o_e o.id
      and n_post = Ts.post env.n_ts env.n_s env.n_e n.id in
      let target =
        if changes (differ env (Symbolic.status o_post) (Symbolic.status n_post)) then
          [ Target_changed { before = ot.target; after = nt.target } ]
        else []
      in
      let fields =
        List.fold_left
          (fun acc (f, _) -> if List.mem f acc then acc else acc @ [ f ])
          [] (ot.updates @ nt.updates)
      in
      let updates =
        List.filter_map
          (fun field ->
            let shared =
              Symbolic.shares_field env.o_sym field
              && List.mem_assoc field (o_spec env).fields
              && List.mem_assoc field (n_spec env).fields
            in
            let changed =
              (not shared)
              || changes
                   (disj env
                      (List.map2 (differ env)
                         (Symbolic.field_terms o_post field)
                         (Symbolic.field_terms n_post field)))
            in
            if changed then
              Some
                (Update_changed
                   {
                     field;
                     before = List.assoc_opt field (updates_of o_written);
                     after = List.assoc_opt field (updates_of n_written);
                   })
            else None)
          fields
      in
      let o_em = emissions_of env.o_ts env.o_s env.o_e o.id
      and n_em = emissions_of env.n_ts env.n_s env.n_e n.id in
      let names ems = List.map (fun (em : Ts.emission) -> em.command) ems in
      let args_differ () =
        let differences =
          List.concat
            (List.map2
               (fun (a : Ts.emission) (b : Ts.emission) ->
                 if List.length a.args = List.length b.args then
                   List.map2 (differ env) a.args b.args
                 else [ truth env ])
               o_em n_em)
        in
        differences <> [] && changes (disj env differences)
      in
      let emits =
        if names o_em = names n_em && not (args_differ ()) then []
        else [ Emits_changed { before = commands_of o_written; after = commands_of n_written } ]
      in
      target @ updates @ emits
  | Reject _, Reject _ | Ignore _, Ignore _ -> []
  | (Transition _ | Reject _ | Ignore _), _ ->
      [ Outcome_changed { before = o_written; after = n_written } ]

(* Compare an old rule with the new rule it may have become *)
let compare_rules env ~by_signature (o : event_rule) (n : event_rule) =
  let old_rule = written env.o_orig o.id and new_rule = written env.n_orig n.id in
  if o.event <> n.event then
    {
      old_rule;
      new_rule;
      by_signature;
      guard = None;
      effects = [ Event_changed { before = o.event; after = n.event } ];
    }
  else
    let g_o = Ts.guard env.o_ts env.o_s env.o_e o.id
    and g_n = Ts.guard env.n_ts env.n_s env.n_e n.id in
    let context = on_event env o.event in
    let guard =
      compare_sets env
        ~what:(Printf.sprintf "the guards of %s and %s" o.id n.id)
        ~names:
          (fields_read env ~event:o.event ~status:true
             (Option.to_list o.guard @ Option.to_list n.guard))
        ~event:o.event ~context g_o g_n
    in
    (* Effects compare where both rules fire; if no input satisfies both
       guards, over every valid input *)
    let both = context @ [ g_o; g_n ] in
    let context =
      if holds env ~what:(Printf.sprintf "the guards of %s and %s" o.id n.id) both then both
      else context
    in
    { old_rule; new_rule; by_signature; guard = Some guard; effects = effects env ~context o n }

(* Match by ID, then by signature (event and source states), preferring
   equivalent pairs, then in rule order *)
let match_rules env =
  let olds = event_rules (o_spec env) and news = event_rules (n_spec env) in
  let by_id =
    List.filter_map
      (fun o -> Option.map (fun n -> (o, n)) (List.find_opt (fun n -> n.id = o.id) news))
      olds
  in
  let paired_old o = List.exists (fun (o', _) -> o'.id = o.id) by_id
  and paired_new n = List.exists (fun (_, n') -> n'.id = n.id) by_id in
  let signature spec r = (r.event, guard_states spec r.guard) in
  let rest_old = List.filter (fun o -> not (paired_old o)) olds
  and rest_new = List.filter (fun n -> not (paired_new n)) news in
  let matched_id =
    List.map (fun (o, n) -> (o.id, compare_rules env ~by_signature:false o n)) by_id
  in
  let matched_sig =
    let rec pair acc rest_new = function
      | [] -> List.rev acc
      | o :: rest -> (
          let candidates =
            List.filter (fun n -> signature (n_spec env) n = signature (o_spec env) o) rest_new
          in
          let compared =
            List.map (fun n -> (n, compare_rules env ~by_signature:true o n)) candidates
          in
          let chosen =
            match List.find_opt (fun (_, m) -> unchanged m) compared with
            | Some c -> Some c
            | None -> ( match compared with c :: _ -> Some c | [] -> None)
          in
          match chosen with
          | Some (n, m) ->
              pair ((o.id, m) :: acc) (List.filter (fun n' -> n'.id <> n.id) rest_new) rest
          | None -> pair acc rest_new rest)
    in
    pair [] rest_new rest_old
  in
  let matched = matched_id @ matched_sig in
  List.map
    (fun o ->
      match List.assoc_opt o.id matched with
      | Some m -> Rule_matched m
      | None -> Rule_removed (written env.o_orig o.id))
    olds
  @ List.filter_map
      (fun n ->
        if List.exists (fun (_, m) -> m.new_rule.id = n.id) matched then None
        else Some (Rule_added (written env.n_orig n.id)))
      news
