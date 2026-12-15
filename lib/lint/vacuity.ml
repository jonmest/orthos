open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

type about =
  | Rule of { id : string; guard : expr; states : string list }
      (** a transition rule; [states] are those its guard can hold in *)
  | Invariant of {
      id : string;
      antecedent : expr;
      consequent : expr;
      state : string option;  (** of a [While in S] invariant *)
      states : string list;
    }
  | Temporal of { id : string; trigger : occurrence list; precedence : bool }
      (** [precedence]: the trigger is the [Q] of [Q only after P] *)

(* [happens]: what a path must reach for the candidate not to be vacuous *)
type candidate = { about : about; happens : Chc.bad }

(* --- Candidates --- *)

let rec disjuncts = function
  | BinOp (Or, l, r) -> disjuncts l @ disjuncts r
  | ( Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
    | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte | And | Implies | Add | Sub | Mul | Div | Mod), _, _)
    | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
      [ e ]

let negate = function
  | Not e -> e
  | BinOp (Eq, l, r) -> BinOp (Neq, l, r)
  | BinOp (Neq, l, r) -> BinOp (Eq, l, r)
  | BinOp (Lt, l, r) -> BinOp (Gte, l, r)
  | BinOp (Lte, l, r) -> BinOp (Gt, l, r)
  | BinOp (Gt, l, r) -> BinOp (Lte, l, r)
  | BinOp (Gte, l, r) -> BinOp (Lt, l, r)
  | ( Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
    | BinOp ((And | Or | Implies | Add | Sub | Mul | Div | Mod), _, _)
    | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
      Not e

let conjoin = function
  | [] -> BoolLit true
  | e :: es -> List.fold_left (fun l r -> BinOp (And, l, r)) e es

(* [not A or C]: the antecedent [A] (every disjunct but the last,
   negated) and the consequent [C]; [None] for a predicate that is not a
   disjunction *)
let implication predicate =
  match List.rev (disjuncts predicate) with
  | consequent :: (_ :: _ as rest) -> Some (conjoin (List.rev_map negate rest), consequent)
  | [ _ ] | [] -> None

let in_state s = BinOp (Eq, Var state_field, Var s)

let candidates ts ~dead =
  let sym = Ts.symbolic ts in
  let spec = Symbolic.spec sym in
  let lower st e = Symbolic.lower sym st [] e in
  let invariant id ~state predicate =
    Option.map
      (fun (antecedent, consequent) ->
        let scoped, states =
          match state with
          | Some s -> (BinOp (And, in_state s, antecedent), [ s ])
          | None -> (antecedent, guard_states spec (Some antecedent))
        in
        {
          about = Invariant { id; antecedent; consequent; state; states };
          happens = Chc.Bad_state (fun st -> lower st scoped);
        })
      (implication predicate)
  in
  let temporal id trigger ~precedence =
    Some
      {
        about = Temporal { id; trigger; precedence };
        happens = Chc.Bad_step (fun st e -> Ts.occurs ts st e trigger);
      }
  in
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { event; guard; outcome = Transition _; _ } when not (List.mem rule.id dead) ->
          let guard = Option.value guard ~default:(BoolLit true) in
          Some
            {
              about = Rule { id = rule.id; guard; states = guard_states spec (Some guard) };
              happens =
                Chc.Bad_step
                  (fun st e ->
                    Z3.Boolean.mk_and (Symbolic.context sym)
                      [ Ts.event_is ts e event; Ts.guard ts st e rule.id ]);
            }
      | EventDriven { outcome = Transition _ | Reject _ | Ignore _; _ } | StateForbidEmit _ -> None
      | Ubiquitous { predicate; _ } -> invariant rule.id ~state:None predicate
      | StateDriven { state; predicate; _ } -> invariant rule.id ~state:(Some state) predicate
      | Temporal (Absence { after; _ }) when List.mem (Enters spec.initial.init_state) after ->
          (* the initial state is the trigger: it occurs at every start *)
          None
      | Temporal (Absence { after = trigger; _ }) -> temporal rule.id trigger ~precedence:false
      | Temporal (Precedence { occurs = trigger; _ }) -> temporal rule.id trigger ~precedence:true)
    spec.rules

let target id c =
  match c.happens with
  | Chc.Bad_state holds -> Bmc.At_state (id, holds)
  | Chc.Bad_step holds -> Bmc.At_step (id, holds)

(* --- Settling --- *)

let id_of = function Rule { id; _ } | Invariant { id; _ } | Temporal { id; _ } -> id
let rule_id c = id_of c.about

(* The candidate can only be about states already reported unreachable:
   a rule or an invariant that holds only in them, or a trigger that
   enters only them, or that only transitions confined to them do *)
let only_unreachable spec ~unreachable about =
  let confined states = states <> [] && List.for_all (fun s -> List.mem s unreachable) states in
  let transitions_doing occurrence =
    List.filter_map
      (fun (rule : rule) ->
        match rule.kind with
        | EventDriven { event; guard; outcome = Transition { commands; _ }; _ } ->
            let does =
              match occurrence with
              | Accepts e -> e = event
              | Emits c -> List.exists (fun (cmd : command_emit) -> cmd.cmd_name = c) commands
              | Enters _ -> false
            in
            if does then Some (guard_states spec guard) else None
        | EventDriven { outcome = Reject _ | Ignore _; _ }
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
            None)
      spec.rules
  in
  match about with
  | Rule { states; _ } | Invariant { states; _ } -> confined states
  | Temporal { trigger; _ } ->
      List.for_all
        (function
          | Enters s -> List.mem s unreachable
          | (Accepts _ | Emits _) as o -> List.for_all confined (transitions_doing o))
        trigger

(* "enters S or accepts E or emits C" *)
let does occurrences =
  String.concat " or "
    (List.map
       (function
         | Enters s -> "enters " ^ s | Accepts e -> "accepts " ^ e | Emits c -> "emits " ^ c)
       occurrences)

let finding spec about ~because =
  let id = id_of about in
  let line = List.find_map (fun (r : rule) -> if r.id = id then Some r.line else None) spec.rules in
  let kind, message =
    match about with
    | Rule { guard; _ } ->
        ( VacuousRule,
          Printf.sprintf
            "%s never fires: its guard `%s` holds in no reachable state (%s), so no path takes \
             this transition; fix the guard or the rules that should lead there, or make it a \
             `reject with` or `ignore because` if it is a deliberate safety net"
            id (string_of_expr guard) because )
    | Invariant { antecedent; consequent; state; _ } ->
        let where = match state with Some s -> " in " ^ s | None -> "" in
        ( VacuousInvariant,
          Printf.sprintf
            "%s holds only vacuously: its antecedent `%s` holds in no reachable state%s (%s), so \
             `%s` is never required; if the antecedent is meant to be impossible, state that \
             instead: `%s`"
            id (string_of_expr antecedent) where because (string_of_expr consequent)
            (string_of_expr (negate antecedent)) )
    | Temporal { trigger; precedence; _ } ->
        ( VacuousTemporal,
          Printf.sprintf "%s is vacuous: no reachable step %s (%s), so the rule %s" id
            (does trigger) because
            (if precedence then "constrains nothing" else "never applies") )
  in
  make ?line Warning kind [ id ] message

let settle ts ~timeout_ms ~budget ~unreachable ~explain candidates =
  let spec = Symbolic.spec (Ts.symbolic ts) in
  List.filter_map
    (fun c ->
      if only_unreachable spec ~unreachable c.about then None
      else if timeout_ms <= 0 || Safety.left budget <= 0 then None
      else
        match Chc.prove ts ~timeout_ms:(min timeout_ms (Safety.left budget)) c.happens with
        | Proved cert ->
            let because =
              match explain c.happens cert with
              | Some inv ->
                  Printf.sprintf "proved by Spacer: the inductive invariant `%s` rules it out" inv
              | None -> "proved by Spacer"
            in
            Some (finding spec c.about ~because)
        | Reachable _ | Unknown _ -> None)
    candidates
