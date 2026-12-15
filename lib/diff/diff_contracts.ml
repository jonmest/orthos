open Ears.Ast
open Smt
module Ts = Transition_system
module F = Ears.Finding
open Diff_types
open Diff_interface
open Diff_query

(* The clauses of the contract of each pure function both specs declare
   with the same signature that the other contract does not imply. The
   arguments and the result are constants of their own, shared by both
   contracts *)
let contracts env =
  let compared (o : fn_decl) =
    match find_fn o.fn_name (n_spec env) with
    | Some n when fn_signature_text o = fn_signature_text n -> Some (o, n)
    | Some _ | None -> None
  in
  List.concat_map
    (fun ((o : fn_decl), (n : fn_decl)) ->
      let const (x, ty) =
        (x, Z3.Expr.mk_fresh_const env.ctx (o.fn_name ^ "#" ^ x) (Symbolic.sort_of_ty env.n_sym ty))
      in
      let args = List.map const o.fn_params in
      let result = const (result_name, o.fn_result) in
      let lower sym clauses =
        let s = Symbolic.fresh_state sym ~tag:"contract" in
        List.map (fun c -> (c, Symbolic.lower sym s (result :: args) c)) clauses
      in
      let o_req = lower env.o_sym o.fn_requires and n_req = lower env.n_sym n.fn_requires in
      let o_ens = lower env.o_sym o.fn_ensures and n_ens = lower env.n_sym n.fn_ensures in
      let all clauses = conj env (List.map snd clauses) in
      let shown kind =
        List.map snd args @ match kind with Ensures -> [ snd result ] | Requires -> []
      in
      let read kind model =
        List.map2
          (fun (x, ty) (_, z) -> (x, Symbolic.read_value env.n_sym model ty z))
          o.fn_params args
        @
        match kind with
        | Ensures -> [ (result_name, Symbolic.read_value env.n_sym model o.fn_result (snd result)) ]
        | Requires -> []
      in
      (* Each of [clauses] that [context] does not imply *)
      let unimplied ~kind ~weakens ~context clauses =
        List.filter_map
          (fun (clause, z) ->
            let what = Printf.sprintf "the contract of %s: %s" o.fn_name (string_of_expr clause) in
            let solver = Minimal.solver env.ctx in
            Symbolic.add env.n_sym solver (context @ [ neg env z ]);
            match Z3.Solver.check solver [] with
            | UNSATISFIABLE -> None
            | UNKNOWN ->
                env.gave_up <- (what ^ ": " ^ Z3.Solver.get_reason_unknown solver) :: env.gave_up;
                None
            | SATISFIABLE ->
                let model =
                  match Minimal.model env.n_sym (context @ [ neg env z ]) ~shown:(shown kind) with
                  | Some m -> Some m
                  | None -> Z3.Solver.get_model solver
                in
                Option.map
                  (fun model ->
                    { fn = o.fn_name; kind; clause; weakens; witness = read kind model })
                  model)
          clauses
      in
      let both_allow = [ all o_req; all n_req ] in
      unimplied ~kind:Requires ~weakens:true ~context:[ all o_req ] n_req
      @ unimplied ~kind:Ensures ~weakens:true ~context:(both_allow @ [ all n_ens ]) o_ens
      @ unimplied ~kind:Requires ~weakens:false ~context:[ all n_req ] o_req
      @ unimplied ~kind:Ensures ~weakens:false ~context:(both_allow @ [ all o_ens ]) n_ens)
    (List.filter_map compared (o_spec env).fns)
