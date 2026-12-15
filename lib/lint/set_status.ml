open Ears.Ast
open Ears.Finding
open Smt

(* The fields an expression reads *)
let reads acc e =
  fold_expr (fun acc x -> match var_name x with Some v -> v :: acc | None -> acc) acc e

(* The child states an update expression forces with [set_status]. A
   status copied from another child ([m[k]->status]) is not forced: that
   child holds it soundly, by induction over the writes checked here. *)
let rec forced acc = function
  | Call ("set_status", [ m; _; QualState (alias, state) ]) -> forced ((alias, state) :: acc) m
  | Call (_, args) -> List.fold_left forced acc args
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ ->
      acc

(* The child's state-driven invariants for [state] that read its fields *)
let constraining (child : spec) state =
  let fields = List.filter (fun f -> f <> state_field) (List.map fst child.fields) in
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | StateDriven { state = s; predicate; _ }
        when s = state && List.exists (fun v -> List.mem v fields) (reads [] predicate) ->
          Some rule.id
      | StateDriven _ | Ubiquitous _ | StateForbidEmit _ | Temporal _ | EventDriven _ -> None)
    child.rules

(* Whether some field values make a valid initial state of the child *)
type initial = Valid | Invalid | Undecided of string

let initial_state (child : spec) =
  let sym = Symbolic.create child in
  let st = Symbolic.fresh_state sym ~tag:"" in
  let solver = Z3.Solver.mk_simple_solver (Symbolic.context sym) in
  Symbolic.add sym solver
    ((Symbolic.initial_declaration sym st :: Symbolic.empty_collections sym st)
    @ Symbolic.domain_axioms sym st
    @ List.map snd (Symbolic.invariants sym st));
  match Z3.Solver.check solver [] with
  | SATISFIABLE -> Valid
  | UNSATISFIABLE -> Invalid
  | UNKNOWN -> Undecided (Z3.Solver.get_reason_unknown solver)

let plural n one many = if n = 1 then one else many

(* Why forcing the child into [state] is unsound, if it is *)
let unsound ~alias ~(child : spec) ~invariants ~initial state =
  let initial_state = child.initial.init_state in
  if state <> initial_state then
    Some
      (Printf.sprintf
         "a sub-machine value holds only its status, so the parent cannot establish %s; create the \
          child in its initial state %s and let it advance through its own events"
         (plural (List.length invariants) "it" "them")
         initial_state)
  else
    match Lazy.force initial with
    | Valid -> None
    | Invalid ->
        Some
          (Printf.sprintf
             "%s is %s's initial state, but no field values satisfy its initial declaration and \
              invariants"
             state alias)
    | Undecided reason ->
        Some
          (Printf.sprintf
             "%s is %s's initial state, but Z3 could not decide whether some field values satisfy \
              its initial declaration and invariants: %s"
             state alias reason)

(* The findings for one rule forcing children into states *)
let check_rule ~children (rule : rule) updates =
  List.fold_left forced [] (List.map snd updates)
  |> List.rev
  |> List.fold_left (fun acc x -> if List.mem x acc then acc else acc @ [ x ]) []
  |> List.filter_map (fun (alias, state) ->
      match List.assoc_opt alias children with
      | None -> None
      | Some (child, initial) -> (
          match constraining child state with
          | [] -> None
          | invariants ->
              let n = List.length invariants in
              Option.map
                (fun why ->
                  make ~line:rule.line Error UnsoundSetStatus (rule.id :: invariants)
                    (Printf.sprintf
                       "%s forces the %s sub-machine into %s with set_status, but %s's invariant%s \
                        %s constrain%s its fields in %s: %s"
                       rule.id alias state alias (plural n "" "s") (String.concat ", " invariants)
                       (plural n "s" "") state why))
                (unsound ~alias ~child ~invariants ~initial state)))

let check ~imported_specs (spec : spec) =
  (* Each child, elaborated, with its initial state checked at most once *)
  let children =
    List.map
      (fun (alias, child) ->
        let child = Ears.Elaborate.spec child in
        (alias, (child, lazy (initial_state child))))
      imported_specs
  in
  List.concat_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { outcome = Transition { updates; _ }; _ } -> check_rule ~children rule updates
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          [])
    spec.rules
