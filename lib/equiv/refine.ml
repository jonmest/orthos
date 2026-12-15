open Ears.Ast
open Smt
module Ts = Transition_system

type violation = {
  obligation : string;
  event : string option;
  message : string;
  witness : Ears.Finding.witness option;
}

type t = { refines : bool; basis : string list; violations : violation list }

(* A branch of the rule that handles [ev] and transitions *)
let transitions_on ev (b : Ts.branch) =
  Ts.changes_state b
  &&
  match b.rule with
  | Some { kind = EventDriven { event; _ }; _ } -> event = ev
  | Some { kind = Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _; _ } | None -> false

let commands_of_branch (b : Ts.branch) =
  match b.rule with
  | Some { kind = EventDriven { outcome = Transition { commands; _ }; _ }; _ } -> commands
  | Some { kind = EventDriven { outcome = Reject _ | Ignore _; _ }; _ }
  | Some { kind = Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _; _ }
  | None ->
      []

let read_witness sym s e ev_opt model =
  let state_w = Symbolic.read_state sym model s ~candidates:(fun _ -> []) in
  let param_w =
    match ev_opt with
    | None -> []
    | Some ev ->
        let decls =
          match find_signature ev (Symbolic.spec sym).events with
          | Some sig_ -> sig_.sig_params
          | None -> []
        in
        let params = Ts.params_of e ev in
        List.filter_map
          (fun (pname, pty) ->
            match List.assoc_opt pname params with
            | Some z -> Some (ev ^ "." ^ pname, Symbolic.read_value sym model pty z)
            | None -> None)
          decls
  in
  state_w @ param_w

let check_unsat ~sym_old ~sym_new s_new e_new ev_opt ~obligation ~message formulas =
  let ctx = Symbolic.context sym_new in
  let solver = Z3.Solver.mk_solver ctx None in
  Symbolic.add sym_old solver [];
  Symbolic.add sym_new solver formulas;
  match Z3.Solver.check solver [] with
  | Z3.Solver.UNSATISFIABLE -> None
  | Z3.Solver.SATISFIABLE ->
      let witness =
        Option.map (read_witness sym_new s_new e_new ev_opt) (Z3.Solver.get_model solver)
      in
      Some { obligation; event = ev_opt; message; witness }
  | Z3.Solver.UNKNOWN ->
      Some
        {
          obligation;
          event = ev_opt;
          message = message ^ " (Z3 returned unknown: " ^ Z3.Solver.get_reason_unknown solver ^ ")";
          witness = None;
        }

(* Two states agree on status and every shared field declared by [old_spec]. *)
let same_old_projection ~sym_old ~old_spec st_a st_b =
  let ctx = Symbolic.context sym_old in
  let status_eq = Z3.Boolean.mk_eq ctx (Symbolic.status st_a) (Symbolic.status st_b) in
  let field_eqs =
    List.concat_map
      (fun (fname, _) ->
        if fname = state_field then []
        else if Symbolic.shares_field sym_old fname then
          List.map2 (Z3.Boolean.mk_eq ctx) (Symbolic.field_terms st_a fname)
            (Symbolic.field_terms st_b fname)
        else [])
      old_spec.fields
  in
  Z3.Boolean.mk_and ctx (status_eq :: field_eqs)

(* Commands emitted by [new_cmds] restricted to commands declared by [old_spec]
   match [old_cmds] in name, order, and argument values. *)
let cmds_match ~sym_old ~sym_new ~old_spec s_old e_old s_new e_new ev old_cmds new_cmds =
  let ctx = Symbolic.context sym_new in
  let old_cmd_names = List.map (fun (c : signature) -> c.sig_name) old_spec.commands in
  let new_obs =
    List.filter (fun (c : command_emit) -> List.mem c.cmd_name old_cmd_names) new_cmds
  in
  if List.length old_cmds <> List.length new_obs then Z3.Boolean.mk_false ctx
  else
    let params_old = Ts.params_of e_old ev in
    let params_new = Ts.params_of e_new ev in
    let checks =
      List.map2
        (fun (oc : command_emit) (nc : command_emit) ->
          if oc.cmd_name <> nc.cmd_name || List.length oc.cmd_args <> List.length nc.cmd_args then
            Z3.Boolean.mk_false ctx
          else
            Z3.Boolean.mk_and ctx
              (List.map2
                 (fun oa na ->
                   let zo = Symbolic.lower sym_old s_old params_old oa in
                   let zn = Symbolic.lower sym_new s_new params_new na in
                   Z3.Boolean.mk_eq ctx zo zn)
                 oc.cmd_args nc.cmd_args))
        old_cmds new_obs
    in
    Z3.Boolean.mk_and ctx checks

let check ?(old_imports = []) ?(new_imports = []) ?(allow_stutter = true) old_spec new_spec =
  let basis = Lint.Z3_check.inductive_basis ~imported_specs:new_imports new_spec in
  let sym_old, sym_new = Symbolic.create_pair ~old_imports ~new_imports old_spec new_spec in
  let ts_old = Ts.create sym_old in
  let ts_new = Ts.create sym_new in
  let ctx = Symbolic.context sym_new in
  let s_old = Symbolic.fresh_state sym_old ~tag:"ref" in
  let s_new = Symbolic.fresh_state sym_new ~tag:"ref" in
  let e_old = Ts.fresh_step ts_old ~tag:"ref" in
  let e_new = Ts.fresh_step ts_new ~tag:"ref" in
  let new_basis_exprs st =
    let invs = Symbolic.invariants sym_new st in
    List.filter_map (fun id -> List.assoc_opt id invs) basis
  in
  let violations = ref [] in
  let add_v = function Some v -> violations := v :: !violations | None -> () in
  (* 1. Initial state refinement: init_new(s) => init_old(s) *)
  add_v
    (check_unsat ~sym_old ~sym_new s_new e_new None ~obligation:"initial"
       ~message:"new spec admits an initial state that the old spec rejects"
       (Symbolic.domain_axioms sym_new s_new
       @ [ Ts.init ts_new s_new; Z3.Boolean.mk_not ctx (Ts.init ts_old s_old) ]));
  (* 2. Invariant refinement: basis_new(s) => inv_old(s) for each old invariant *)
  List.iter
    (fun (inv_id, inv_z) ->
      add_v
        (check_unsat ~sym_old ~sym_new s_new e_new None ~obligation:("invariant:" ^ inv_id)
           ~message:
             (Printf.sprintf "old invariant %s does not hold on the new spec's inductive basis"
                inv_id)
           (Symbolic.domain_axioms sym_new s_new
           @ new_basis_exprs s_new
           @ [ Z3.Boolean.mk_not ctx inv_z ])))
    (Symbolic.invariants sym_old s_old);
  (* 3. Step-wise simulation for every event of new_spec *)
  let old_cmd_names = List.map (fun (c : signature) -> c.sig_name) old_spec.commands in
  let old_events = Ts.events ts_old in
  List.iter
    (fun ev ->
      let new_branches = Ts.branches ts_new s_new e_new |> List.filter (transitions_on ev) in
      let old_branches =
        if List.mem ev old_events then
          Ts.branches ts_old s_old e_old |> List.filter (transitions_on ev)
        else []
      in
      List.iter
        (fun (nb : Ts.branch) ->
          let new_cmds = commands_of_branch nb in
          let new_obs_cmds =
            List.filter (fun (c : command_emit) -> List.mem c.cmd_name old_cmd_names) new_cmds
          in
          let rule_id = match nb.rule with Some r -> r.id | None -> "<branch>" in
          let matched_old =
            List.map
              (fun (ob : Ts.branch) ->
                Z3.Boolean.mk_and ctx
                  [
                    ob.fires;
                    same_old_projection ~sym_old ~old_spec ob.post nb.post;
                    cmds_match ~sym_old ~sym_new ~old_spec s_old e_old s_new e_new ev
                      (commands_of_branch ob) new_cmds;
                  ])
              old_branches
          in
          let stutter =
            if allow_stutter && new_obs_cmds = [] then
              [ same_old_projection ~sym_old ~old_spec s_old nb.post ]
            else []
          in
          let allowed = Z3.Boolean.mk_or ctx (matched_old @ stutter) in
          let old_ev_assump =
            if List.mem ev old_events then
              [ Ts.event_is ts_old e_old ev; Ts.well_formed ts_old e_old ]
            else []
          in
          add_v
            (check_unsat ~sym_old ~sym_new s_new e_new (Some ev) ~obligation:("step:" ^ rule_id)
               ~message:
                 (Printf.sprintf
                    "new transition %s on event %s is not simulated by any old transition%s" rule_id
                    ev
                    (if allow_stutter then " (nor stuttering)" else ""))
               (Symbolic.domain_axioms sym_new s_new
               @ new_basis_exprs s_new @ old_ev_assump
               @ [
                   Ts.event_is ts_new e_new ev;
                   Ts.well_formed ts_new e_new;
                   nb.fires;
                   Z3.Boolean.mk_not ctx allowed;
                 ])))
        new_branches)
    (Ts.events ts_new);
  let violations = List.rev !violations in
  { refines = violations = []; basis; violations }

let to_text ~old_file ~new_file (r : t) =
  let buf = Buffer.create 512 in
  let add fmt = Printf.bprintf buf fmt in
  if r.refines then (
    add "OK: %s refines %s (initial states, invariants, and all transitions simulated)\n" new_file
      old_file;
    if r.basis <> [] then add "  inductive basis: %s\n" (String.concat ", " r.basis))
  else (
    add "FAIL: %s does NOT refine %s (%d violation%s)\n" new_file old_file
      (List.length r.violations)
      (if List.length r.violations = 1 then "" else "s");
    List.iter
      (fun (v : violation) ->
        add "  [%s] %s\n" v.obligation v.message;
        match v.witness with
        | None -> ()
        | Some pairs ->
            add "    witness: %s\n"
              (String.concat ", "
                 (List.map (fun (k, vl) -> k ^ " = " ^ Ears.Finding.string_of_value vl) pairs)))
      r.violations);
  Buffer.contents buf
