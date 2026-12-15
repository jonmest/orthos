open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system
open Z3_env

(* A field role's invariant is a declaration of what the field is: never
   reported as implied by others, though it may imply them *)
let find_redundancies env =
  let roles = List.map field_role_id env.spec.field_roles in
  List.filter (fun (id, _) -> not (List.mem id roles)) env.invariants
  |> List.filter_map (fun (target_id, target) ->
      let s = solver env in
      Symbolic.add env.sym s env.axioms;
      (* Track all other invariants so the unsat core only names the
         subsuming ones *)
      List.iter
        (fun (id, z) ->
          if id <> target_id then
            Symbolic.assert_and_track env.sym s z (Z3.Boolean.mk_const_s env.ctx id))
        env.invariants;
      Symbolic.add env.sym s [ Z3.Boolean.mk_not env.ctx target ];
      match Z3.Solver.check s [] with
      | UNSATISFIABLE -> (
          (* The pure functions the invariant calls *)
          let calls =
            List.concat_map
              (fun (r : rule) ->
                match r.kind with
                | (Ubiquitous { predicate; _ } | StateDriven { predicate; _ }) when r.id = target_id
                  ->
                    fns_called env.spec [ predicate ]
                | Ubiquitous _ | StateDriven _ | EventDriven _ | StateForbidEmit _ | Temporal _ ->
                    [])
              env.spec.rules
          in
          match core s with
          | [] when calls <> [] ->
              Some
                (finding env Warning RedundantInvariant [ target_id ]
                   (Printf.sprintf "%s is redundant (it follows from %s)" target_id
                      (contracts_phrase calls)))
          | [] ->
              Some
                (finding env Warning VacuousInvariant [ target_id ]
                   (Printf.sprintf
                      "%s is always true: the field types and configuration bounds alone imply it, \
                       so it constrains nothing; state what was meant"
                      target_id))
          | core ->
              Some
                (finding env Warning RedundantInvariant (target_id :: core)
                   (Printf.sprintf "%s is redundant (subsumed by %s)" target_id
                      (String.concat ", " core))))
      | SATISFIABLE | UNKNOWN -> None)

(* Some field values satisfy the initial declaration and the invariants in
   its state; Set and Map fields start empty *)
let check_initial env =
  let init = env.spec.initial in
  with_solver env.bg_tracked (fun s ->
      Symbolic.add env.sym s (Symbolic.empty_collections env.sym env.s);
      Symbolic.assert_and_track env.sym s
        (Symbolic.initial_declaration env.sym env.s)
        (Z3.Boolean.mk_const_s env.ctx initial_id);
      let initial_finding kind rule_ids message =
        make ~line:init.init_line Error kind rule_ids message
      in
      match Z3.Solver.check s [] with
      | SATISFIABLE -> []
      | UNSATISFIABLE ->
          let core = List.filter (fun id -> id <> initial_id) (core s) in
          [
            initial_finding NoInitialState (initial_id :: core)
              (Printf.sprintf
                 "no valid initial state: no field values satisfy the initial declaration and the \
                  invariants that apply in %s (unsat core shown; Set and Map fields start empty)"
                 init.init_state);
          ]
      | UNKNOWN ->
          [
            initial_finding Unknown [ initial_id ]
              (Printf.sprintf "Z3 returned unknown while checking the initial state: %s"
                 (Z3.Solver.get_reason_unknown s));
          ])
