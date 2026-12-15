open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

(* A call of a pure function, and the conditions under which evaluating
   the expression it is in makes it: the generated code evaluates the
   right operand of [and] only when the left one holds, and of [or] only
   when it does not *)
type site = { call : expr; fn : fn_decl; args : expr list; context : expr list }

let rec sites (spec : spec) ~context e =
  let go = sites spec ~context in
  match e with
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ -> []
  | BinOp (And, l, r) -> go l @ sites spec ~context:(context @ [ l ]) r
  | BinOp (Or, l, r) -> go l @ sites spec ~context:(context @ [ Not l ]) r
  | BinOp (Implies, l, r) -> go l @ sites spec ~context:(context @ [ l ]) r
  | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte | Add | Sub | Mul | Div | Mod), l, r)
  | In (l, r)
  | Index (l, r) ->
      go l @ go r
  | Not a | FieldAccess (a, _) | Quant (_, _, _, a) -> go a
  | Call (name, args) -> (
      List.concat_map go args
      @ match find_fn name spec with Some fn -> [ { call = e; fn; args; context } ] | None -> [])

(* A clause of the function's contract at the call: its params replaced by
   the arguments *)
let at (site : site) clause =
  let bound = List.combine (List.map fst site.fn.fn_params) site.args in
  map_expr
    (function
      | Var p as v -> Option.value (List.assoc_opt p bound) ~default:v
      | ( IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
        | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
          e)
    clause

(* Where in a rule a call is *)
type place = Guard | Update of string | Argument of string | Invariant

let where = function
  | Guard -> "in its guard"
  | Update f -> Printf.sprintf "in its update of %s" f
  | Argument c -> Printf.sprintf "in an argument of %s" c
  | Invariant -> "in the invariant"

(* Every call site of a rule, with where it is *)
let rule_sites (spec : spec) (rule : rule) =
  match rule.kind with
  | Ubiquitous { predicate; _ } | StateDriven { predicate; _ } ->
      List.map (fun s -> (Invariant, s)) (sites spec ~context:[] predicate)
  | StateForbidEmit _ | Temporal _ -> []
  | EventDriven { guard; outcome; _ } -> (
      List.map (fun s -> (Guard, s)) (Option.fold ~none:[] ~some:(sites spec ~context:[]) guard)
      @
      match outcome with
      | Transition { updates; commands; _ } ->
          List.concat_map
            (fun (f, rhs) -> List.map (fun s -> (Update f, s)) (sites spec ~context:[] rhs))
            updates
          @ List.concat_map
              (fun (c : command_emit) ->
                List.concat_map
                  (fun a -> List.map (fun s -> (Argument c.cmd_name, s)) (sites spec ~context:[] a))
                  c.cmd_args)
              commands
      | Reject _ | Ignore _ -> [])

let advice =
  "make the call only where the contract allows it: add the condition to the guard before the \
   call, or keep the fields in range with an invariant"

let candidate (cx : Triage.context) (rule : rule) (place, (site : site)) clause =
  let sym = Ts.symbolic cx.ts in
  let ctx = Symbolic.context sym in
  let lower st e params = Symbolic.lower sym st params e in
  let event, params_of =
    match rule.kind with
    | EventDriven { event; _ } -> (Some event, fun e -> Ts.params_of e event)
    | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> (None, fun _ -> [])
  in
  (* The call is made, and the clause does not hold at its arguments *)
  let violated st e =
    let params = params_of e in
    let made =
      match place with
      | Guard -> [ Ts.tried cx.ts st e rule.id ]
      | Update _ | Argument _ -> [ Ts.fires cx.ts st e rule.id ]
      | Invariant -> (
          match rule.kind with
          | StateDriven { state; _ } -> [ Symbolic.in_state sym st state ]
          | Ubiquitous _ | StateForbidEmit _ | Temporal _ | EventDriven _ -> [])
    in
    Z3.Boolean.mk_and ctx
      (made
      @ List.map (fun c -> lower st c params) site.context
      @ [ Z3.Boolean.mk_not ctx (lower st (at site clause) params) ])
  in
  let solver = cx.background () in
  Symbolic.add sym solver
    ((match event with Some _ -> [ Ts.well_formed cx.ts cx.e ] | None -> [])
    @ [ violated cx.s cx.e ]);
  let line = rule.line in
  let head =
    Printf.sprintf "%s calls %s %s where its requires `%s` does not hold" rule.id
      (string_of_expr site.call) (where place) (string_of_expr clause)
  in
  match Z3.Solver.check solver [] with
  | UNSATISFIABLE -> None
  | UNKNOWN ->
      Some
        (Triage.settled
           (make ~line Error Unknown [ rule.id ]
              (Printf.sprintf "Z3 returned unknown while checking the requires of %s in %s: %s"
                 site.fn.fn_name rule.id
                 (Z3.Solver.get_reason_unknown solver))))
  | SATISFIABLE ->
      (* The fields the call's arguments read *)
      let fields =
        state_field
        :: List.filter
             (fun v -> List.mem_assoc v (Symbolic.spec sym).fields)
             (List.fold_left expr_vars [] site.args)
      in
      let made_by =
        match event with
        | Some _ -> "the counterexample's last step makes the call"
        | None -> "the counterexample ends in a state where the invariant makes the call"
      in
      Some
        {
          Triage.finding =
            make ~line ?event Error FnPrecondition [ rule.id ]
              ?witness:(cx.witness solver ~fields ~event:(Option.value event ~default:""))
              (Printf.sprintf "%s (witness: a state satisfying the invariants where it does); %s"
                 head advice);
          triage =
            Some
              {
                target =
                  (fun id ->
                    match event with
                    | Some _ -> Bmc.At_step (id, violated)
                    | None -> Bmc.At_state (id, fun st -> violated st cx.e));
                fields = (match event with Some _ -> fields | None -> []);
                reached = Printf.sprintf "%s: %s; %s" head made_by advice;
                unreached =
                  (fun depth ->
                    Printf.sprintf
                      "%s, but only in states not reached within %s (witness: a state satisfying \
                       the invariants where it does); %s"
                      head (Triage.steps depth) advice);
              };
        }

(* A call made under the same conditions as an earlier one of the rule
   (the same call in an update and in a command argument) is the same
   call: one finding is enough *)
let distinct placed =
  let made = function Guard -> 0 | Update _ | Argument _ -> 1 | Invariant -> 2 in
  List.fold_left
    (fun acc ((place, site) as p) ->
      if
        List.exists
          (fun (place', site') ->
            made place = made place' && site.call = site'.call && site.context = site'.context)
          acc
      then acc
      else acc @ [ p ])
    [] placed

let candidates (cx : Triage.context) =
  let spec = Symbolic.spec (Ts.symbolic cx.ts) in
  if not (has_fns spec) then []
  else
    List.concat_map
      (fun rule ->
        List.concat_map
          (fun ((_, site) as placed) ->
            List.filter_map (candidate cx rule placed) site.fn.fn_requires)
          (distinct (rule_sites spec rule)))
      spec.rules
