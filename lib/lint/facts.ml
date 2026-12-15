open Ears.Ast
open Smt
module Ts = Transition_system

type family = Sum | Relation | State_value | State_bound | Bound | Proof
type t = { state : string option; predicate : expr; family : family }

let string_of_family = function
  | Sum -> "sum"
  | Relation -> "relation"
  | State_value -> "state-value"
  | State_bound -> "state-bound"
  | Bound -> "bound"
  | Proof -> "proof"

let rule_text (spec : spec) ~id g =
  match g.state with
  | None ->
      Printf.sprintf "[%s] Every %s shall have %s." id spec.entity_name (string_of_expr g.predicate)
  | Some s ->
      Printf.sprintf "[%s] While in %s, %s shall have %s." id s spec.entity_name
        (string_of_expr g.predicate)

let as_rule (spec : spec) ~id ~line g =
  let entity = spec.entity_name and predicate = g.predicate in
  {
    id;
    line;
    critical = false;
    kind =
      (match g.state with
      | None -> Ubiquitous { entity; predicate }
      | Some state -> StateDriven { state; entity; predicate });
  }

let holds sym st g =
  let p = Symbolic.lower sym st [] g.predicate in
  match g.state with
  | None -> p
  | Some s -> Z3.Boolean.mk_implies (Symbolic.context sym) (Symbolic.in_state sym st s) p

let stated (spec : spec) =
  let spec = Ears.Elaborate.spec spec in
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | Ubiquitous { predicate; _ } -> Some (rule.id, { state = None; predicate; family = Proof })
      | StateDriven { state; predicate; _ } ->
          Some (rule.id, { state = Some state; predicate; family = Proof })
      | StateForbidEmit _ | Temporal _ | EventDriven _ -> None)
    spec.rules

(* --- Candidates --- *)

let ints acc e =
  List.fold_left (fun acc n -> if List.mem n acc then acc else acc @ [ n ]) acc (int_literals e)

(* Every expression of the spec *)
let expressions (spec : spec) =
  Option.to_list spec.initial.init_where
  @ List.filter_map (fun c -> c.config_where) spec.configs
  @ List.concat_map
      (fun (rule : rule) ->
        match rule.kind with
        | Ubiquitous { predicate; _ } | StateDriven { predicate; _ } -> [ predicate ]
        | EventDriven { guard; outcome; _ } -> (
            Option.to_list guard
            @
            match outcome with
            | Transition { updates; commands; _ } ->
                List.map snd updates @ List.concat_map (fun c -> c.cmd_args) commands
            | Reject _ | Ignore _ -> [])
        | StateForbidEmit _ | Temporal _ -> [])
      spec.rules

(* The constants facts compare with: 0, 1 and the numbers the spec writes,
   smallest magnitude first, at most [n] of them; then the Int
   configuration values *)
(* An Int, plain or of a named Int type *)
let is_int ty =
  match erase ty with
  | TInt -> true
  | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _ -> false

let constants ?(n = 8) (spec : spec) =
  let numbers =
    List.fold_left ints [ 0; 1 ] (expressions spec)
    |> List.sort_uniq (fun a b -> compare (abs a, a) (abs b, b))
    |> List.filteri (fun i _ -> i < n)
  in
  List.map (fun k -> IntLit k) numbers
  @ List.filter_map
      (fun c -> if is_int c.config_ty then Some (Var c.config_name) else None)
      spec.configs

let written (spec : spec) =
  List.concat_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { outcome = Transition { updates; _ }; _ } -> List.map fst updates
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          [])
    spec.rules

let rec pairs = function [] -> [] | x :: rest -> List.map (fun y -> (x, y)) rest @ pairs rest

(* Pairs of fields the spec relates: they occur in one guard, invariant
   or initial condition, one is set from an expression that reads the
   other, or one transition sets both from a common value. A
   relation between fields the spec never relates (two counters that are
   both 0 until something happens) is a coincidence, not a guarantee
   anyone relies on. A conjunction relates its operands only within
   each one *)
(* Two fields one transition updates from a common value (refunded +
   amount and remaining - amount) move together *)
let moved_together updates =
  let reads (f, e) = List.filter (fun v -> v <> f) (expr_vars [] e) in
  List.concat_map
    (fun (((f, _) as u), ((g, _) as v)) ->
      if List.exists (fun x -> List.mem x (reads v)) (reads u) then [ [ f; g ] ] else [])
    (pairs updates)

let related (spec : spec) =
  let together vars = pairs (List.sort_uniq compare vars) in
  let groups_of e = List.map (expr_vars []) (conjuncts e) in
  let groups =
    List.concat_map
      (fun (rule : rule) ->
        match rule.kind with
        | Ubiquitous { predicate; _ } | StateDriven { predicate; _ } -> groups_of predicate
        | EventDriven { guard; outcome; _ } -> (
            Option.fold ~none:[] ~some:groups_of guard
            @
            match outcome with
            | Transition { updates; _ } ->
                List.map (fun (f, e) -> f :: expr_vars [] e) updates @ moved_together updates
            | Reject _ | Ignore _ -> [])
        | StateForbidEmit _ | Temporal _ -> [])
      spec.rules
  in
  let initial = Option.fold ~none:[] ~some:groups_of spec.initial.init_where in
  List.concat_map together (initial @ groups)

(* The template facts, each with its score (higher: more useful) *)
let templates (spec : spec) =
  let ks = constants spec in
  (* Int fields, plain or of a named Int type *)
  let ints_of fields = List.filter_map (fun (f, ty) -> if is_int ty then Some f else None) fields in
  let type_of f = List.assoc_opt f (entity_fields spec) in
  let entity_ints = ints_of (List.tl (entity_fields spec)) in
  let cmp op f k = BinOp (op, Var f, k) in
  let bounds f = List.concat_map (fun k -> [ cmp Gte f k; cmp Lte f k ]) ks in
  let related = related spec in
  let relations fs =
    List.concat_map
      (fun (f, g) ->
        [
          BinOp (Lte, Var f, Var g);
          BinOp (Lte, Var g, Var f);
          BinOp (Lt, Var f, Var g);
          BinOp (Lt, Var g, Var f);
          BinOp (Eq, Var f, Var g);
        ])
      (* named types never mix: only fields of one type are compared *)
      (List.filter
         (fun (f, g) ->
           type_of f = type_of g && (List.mem (f, g) related || List.mem (g, f) related))
         (pairs fs))
  in
  (* Conservation: one field the sum of two others, or bounded by it, when
     the spec relates the three (refunded + remaining == captured) *)
  let sums fs =
    let relates a b = List.mem (a, b) related || List.mem (b, a) related in
    List.concat_map
      (fun h ->
        List.concat_map
          (fun (f, g) ->
            if
              h = f || h = g
              || type_of f <> type_of h
              || type_of g <> type_of h
              (* connected: at least two of the three pairs are related *)
              || List.length (List.filter Fun.id [ relates f g; relates f h; relates g h ]) < 2
            then []
            else
              let sum = BinOp (Add, Var f, Var g) in
              [ BinOp (Eq, sum, Var h); BinOp (Lte, sum, Var h) ])
          (pairs fs))
      fs
  in
  let everywhere =
    List.map (fun p -> ({ state = None; predicate = p; family = Sum }, 55)) (sums entity_ints)
    @ List.map
        (fun p -> ({ state = None; predicate = p; family = Relation }, 50))
        (relations entity_ints)
    @ List.map
        (fun p -> ({ state = None; predicate = p; family = Bound }, 20))
        (List.concat_map bounds entity_ints)
  in
  let in_state s =
    let fields = List.filter (fun (f, _) -> f <> state_field) (fields_in spec s) in
    let at family score p = ({ state = Some s; predicate = p; family }, score) in
    List.map (at Relation 40) (relations (ints_of fields))
    @ List.concat_map
        (fun (f, ty) ->
          match erase ty with
          | TInt ->
              List.map (fun k -> at State_value 30 (cmp Eq f k)) ks
              @ List.map (at State_bound 25) (bounds f)
          | TBool -> [ at State_value 35 (Var f); at State_value 35 (Not (Var f)) ]
          | TEnum e ->
              List.map
                (fun v -> at State_value 35 (BinOp (Eq, Var f, EnumLit (e, v))))
                (enum_values spec e)
          | TString | TState _ | TSet _ | TMap _ | TRef _ | TNamed _ -> [])
        fields
  in
  let written = written spec in
  List.map
    (fun (g, score) ->
      (* a field no rule writes keeps its initial value: facts about it
         mostly restate the initial declaration *)
      let dynamic = List.exists (fun f -> List.mem f written) (expr_vars [] g.predicate) in
      (g, if dynamic then score else score - 15))
    (everywhere @ List.concat_map in_state spec.states)

(* --- Proving: the largest inductive subset --- *)

let lemma_candidates sym =
  List.map (fun (g, _) st -> holds sym st g) (templates (Symbolic.spec sym))
