open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

(* A value a transition rule makes of a range type: an update of a field,
   or an argument of a command it emits *)
type obligation = {
  rule : rule;
  event : string;
  slot : string;  (** what gets the value, for messages: "pct", "Refund(amount)" *)
  ty : ty;
  value : expr;
}

let obligations (spec : spec) =
  let ranged ty = Option.is_some (range_of ty) in
  List.concat_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { event; outcome = Transition { updates; commands; _ }; _ } ->
          List.filter_map
            (fun (f, value) ->
              match List.assoc_opt f spec.fields with
              | Some ty when ranged ty -> Some { rule; event; slot = f; ty; value }
              | Some _ | None -> None)
            updates
          @ List.concat_map
              (fun (c : command_emit) ->
                match find_signature c.cmd_name spec.commands with
                | Some s when List.length s.sig_params = List.length c.cmd_args ->
                    List.filter_map
                      (fun ((p, ty), value) ->
                        if ranged ty then
                          Some
                            { rule; event; slot = Printf.sprintf "%s(%s)" c.cmd_name p; ty; value }
                        else None)
                      (List.combine s.sig_params c.cmd_args)
                | Some _ | None -> [])
              commands
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          [])
    spec.rules

(* The rule fires and makes a value outside the range *)
let leaves cx o st e =
  let sym = Ts.symbolic cx.Triage.ts in
  let value = Symbolic.lower sym st (Ts.params_of e o.event) o.value in
  match Symbolic.typed_value sym o.ty value with
  | Some within ->
      Z3.Boolean.mk_and (Symbolic.context sym)
        [ Ts.fires cx.ts st e o.rule.id; Z3.Boolean.mk_not (Symbolic.context sym) within ]
  | None -> Z3.Boolean.mk_false (Symbolic.context sym)

let candidate (cx : Triage.context) o =
  let id = o.rule.id and line = o.rule.line in
  let solver = cx.background () in
  Z3.Solver.add solver [ Ts.well_formed cx.ts cx.e; leaves cx o cx.s cx.e ];
  match Z3.Solver.check solver [] with
  | UNSATISFIABLE -> None
  | UNKNOWN ->
      Some
        (Triage.settled
           (make ~line Error Unknown [ id ]
              (Printf.sprintf "Z3 returned unknown while checking the range of %s in %s: %s" o.slot
                 id
                 (Z3.Solver.get_reason_unknown solver))))
  | SATISFIABLE ->
      let spec = Symbolic.spec (Ts.symbolic cx.ts) in
      let reads = List.filter (fun v -> List.mem_assoc v spec.fields) (expr_vars [] o.value) in
      let fields = cx.event_fields o.event @ List.filter (fun f -> f <> state_field) reads in
      let fields =
        List.fold_left (fun acc f -> if List.mem f acc then acc else acc @ [ f ]) [] fields
      in
      let what =
        match o.ty with
        | TNamed n -> describe_named n
        | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TSet _ | TMap _ ->
            string_of_ty o.ty
      in
      let head =
        Printf.sprintf "%s can make %s = `%s` outside %s" id o.slot (string_of_expr o.value) what
      in
      let advice =
        "guard the rule so that the value stays in the range, or widen the type's range if the \
         value is legitimate"
      in
      Some
        {
          Triage.finding =
            make ~line ~event:o.event Error RangeViolation [ id ]
              ?witness:(cx.witness solver ~fields ~event:o.event)
              (Printf.sprintf "%s (witness is a state that satisfies the invariants); %s" head
                 advice);
          triage =
            Some
              {
                target = Triage.at_step (leaves cx o);
                fields;
                reached =
                  Printf.sprintf
                    "%s on a path from a valid initial state (counterexample below; witness is the \
                     pre-state of its last step); %s"
                    head advice;
                unreached =
                  (fun depth ->
                    Printf.sprintf
                      "%s, but only from states not reached within %s of a valid initial state \
                       (witness is such a state); %s"
                      head (Triage.steps depth) advice);
              };
        }

let candidates (cx : Triage.context) =
  List.filter_map (candidate cx) (obligations (Symbolic.spec (Ts.symbolic cx.ts)))
