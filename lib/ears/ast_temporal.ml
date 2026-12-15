(* Temporal rules, and the contracts a rule assumes. *)

open Ast_core
open Ast_payload

let occurrence_name = function Enters n | Accepts n | Emits n -> n

(* Occurrences as rule text: a [verb] phrase ("enter A or B or emit C")
   or the noun phrase of a trigger ("A or C is emitted"), where a bare
   name is a state or an event *)
let string_of_occurrences ~verb occs =
  let verb_of = function Enters _ -> "enter" | Accepts _ -> "accept" | Emits _ -> "emit" in
  let rec go previous = function
    | [] -> []
    | o :: rest ->
        let name = occurrence_name o in
        let word =
          if verb then
            match previous with
            | Some p when verb_of p = verb_of o -> name
            | Some _ | None -> verb_of o ^ " " ^ name
          else match o with Enters _ | Accepts _ -> name | Emits _ -> name ^ " is emitted"
        in
        word :: go (Some o) rest
  in
  String.concat " or " (go None occs)

(* Occurrences in messages: "entering S or accepting E or emitting C" *)
let doing occs =
  String.concat " or "
    (List.map
       (function
         | Enters s -> "entering " ^ s | Accepts e -> "accepting " ^ e | Emits c -> "emitting " ^ c)
       occs)

(* The sentence of a temporal rule, after its ID, without the final dot *)
let string_of_pattern = function
  | Absence { after; never; until = [] } ->
      Printf.sprintf "After %s, the system shall never %s"
        (string_of_occurrences ~verb:false after)
        (string_of_occurrences ~verb:true never)
  | Absence { after; never; until } ->
      Printf.sprintf "After %s, the system shall not %s until %s"
        (string_of_occurrences ~verb:false after)
        (string_of_occurrences ~verb:true never)
        (string_of_occurrences ~verb:false until)
  | Precedence { occurs; only_after } ->
      Printf.sprintf "The system shall %s only after %s"
        (string_of_occurrences ~verb:true occurs)
        (string_of_occurrences ~verb:false only_after)

(* Every occurrence a pattern names *)
let pattern_occurrences = function
  | Absence { after; never; until } -> after @ never @ until
  | Precedence { occurs; only_after } -> occurs @ only_after

(* The temporal rules of a spec, in rule order *)
let temporal_rules (spec : spec) =
  List.filter_map
    (fun rule ->
      match rule.kind with
      | Temporal p -> Some (rule.id, p)
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | EventDriven _ -> None)
    spec.rules

(* The pure functions whose contracts a proof of the safety rule assumes:
   those it calls itself, and those an event rule calls where it changes
   what the rule reads, in its guard or in the update of a field the rule
   reads (or of what those read, and so on). A forbidden emission or a
   temporal rule is about which rules fire: it assumes every contract an
   event rule's guard or update relies on. None for an event rule, which
   is not proved. *)
let contracts_assumed (spec : spec) (rule : rule) =
  let transitions =
    List.filter_map
      (fun (r : rule) ->
        match r.kind with
        | EventDriven { guard; outcome = Transition { target; updates; _ }; _ } ->
            Some (guard, target, updates)
        | EventDriven { outcome = Reject _ | Ignore _; _ }
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
            None)
      spec.rules
  in
  (* What the rules that write [reads] read to do it *)
  let feeding reads =
    List.concat_map
      (fun (guard, target, updates) ->
        let written =
          (match target with Goto _ -> [ state_field ] | Stay -> []) @ List.map fst updates
        in
        if List.exists (fun f -> List.mem f reads) written then
          Option.to_list guard
          @ List.filter_map (fun (f, rhs) -> if List.mem f reads then Some rhs else None) updates
        else [])
      transitions
  in
  let rec close reads =
    let more = List.fold_left expr_vars reads (feeding reads) in
    if List.length more = List.length reads then reads else close more
  in
  match rule.kind with
  | Ubiquitous { predicate; _ } ->
      fns_called spec (predicate :: feeding (close (expr_vars [] predicate)))
  | StateDriven { predicate; _ } ->
      fns_called spec (predicate :: feeding (close (expr_vars [ state_field ] predicate)))
  | StateForbidEmit _ | Temporal _ ->
      fns_called spec
        (List.concat_map
           (fun (guard, _, updates) -> Option.to_list guard @ List.map snd updates)
           transitions)
  | EventDriven _ -> []

(* "refund's contract", "the contracts of refund and fee" *)
let contracts_phrase = function
  | [] -> ""
  | [ fn ] -> fn ^ "'s contract"
  | fns ->
      let rec join = function
        | [] -> ""
        | [ x ] -> x
        | [ x; y ] -> x ^ " and " ^ y
        | x :: rest -> x ^ ", " ^ join rest
      in
      "the contracts of " ^ join fns

(* A safety rule: what lint establishes with evidence (an invariant, a
   forbidden emission or a temporal rule), as opposed to an event rule *)
let is_safety_rule (rule : rule) =
  match rule.kind with
  | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> true
  | EventDriven _ -> false

(* [n] fresh rule IDs for rules a tool suggests, in the spec's style: the
   prefix most of its rules use and numbers after its highest *)
let fresh_rule_ids (spec : spec) n =
  let numbered =
    List.filter_map
      (fun (r : rule) ->
        match String.rindex_opt r.id '-' with
        | Some i ->
            Option.map
              (fun k -> (String.sub r.id 0 i, k))
              (int_of_string_opt (String.sub r.id (i + 1) (String.length r.id - i - 1)))
        | None -> None)
      spec.rules
  in
  let count p = List.length (List.filter (fun (q, _) -> q = p) numbered) in
  let prefix =
    List.fold_left
      (fun best (p, _) ->
        match best with Some b when count b >= count p -> best | Some _ | None -> Some p)
      None numbered
    |> Option.value ~default:"Q"
  in
  let highest = List.fold_left (fun m (p, k) -> if p = prefix then max m k else m) 0 numbered in
  let taken id = List.exists (fun (r : rule) -> r.id = id) spec.rules in
  let rec next k acc remaining =
    if remaining = 0 then List.rev acc
    else
      let id = Printf.sprintf "%s-%02d" prefix k in
      if taken id then next (k + 1) acc remaining else next (k + 1) (id :: acc) (remaining - 1)
  in
  next (highest + 1) [] n
