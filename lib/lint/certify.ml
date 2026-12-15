open Ears.Ast
open Ears.Finding
open Smt

type rule_status =
  | Proved of {
      how : proof_method;
      lemmas : string list;
      obligations : Smtlib_export.obligation list;
    }
  | Unproved of string

type rule_certificate = { rule_id : string; status : rule_status }
type bundle = { domain : string; spec_hash : string; rules : rule_certificate list }

let bad_of sym ts (r : rule) =
  let ctx = Symbolic.context sym in
  match r.kind with
  | Ubiquitous _ | StateDriven _ ->
      Some
        (Chc.Bad_state
           (fun st ->
             let inv = List.assoc r.id (Symbolic.invariants sym st) in
             Z3.Boolean.mk_not ctx inv))
  | StateForbidEmit { state; commands; _ } ->
      Some (Chc.Bad_step (fun st e -> Transition_system.emits_in ts st e ~state commands))
  | EventDriven _ | Temporal _ -> None

let evidence_of evidence id =
  List.find_map
    (fun (e : evidence) ->
      match e.subject with
      | Rule rid when rid = id -> Some e.level
      | Rule _ | Obligation _ | Correlation _ -> None)
    evidence

let readable_lemmas sym cert =
  let s = Symbolic.fresh_state sym ~tag:"cert_read" in
  Chc.lemmas cert s
  |> List.filter_map (fun l -> Option.map string_of_expr (Symbolic.to_expr sym s l))

(* The proof again, the way lint found it: Spacer, or the inferred lemmas
   that are inductive together *)
let reprove ts ~timeout_ms ~known (how : Ears.Finding.proof_method) bad =
  match how with
  | Strengthened -> (
      let strengthened =
        Houdini.certificate ts ~timeout_ms
          (Lemmas.candidates ~templates:true ts
             ~monitors:(List.map fst (Symbolic.monitors (Transition_system.symbolic ts))))
      in
      match Chc.by_lemmas ts ~timeout_ms (known @ Option.to_list strengthened) bad with
      | Some cert -> Chc.Proved cert
      | None -> Chc.Unknown "the inferred lemmas no longer prove it")
  | Inductive | Spacer -> Chc.prove ts ~timeout_ms ~known bad

let certify_spec ?(imported_specs = []) ?(depth = Bmc.default_depth)
    ?(proof_timeout_ms = Chc.default_timeout_ms)
    ?(proof_budget_ms = Z3_check.default_proof_budget_ms) (spec : spec) =
  let lint_res = Z3_check.lint ~imported_specs ~depth ~proof_timeout_ms ~proof_budget_ms spec in
  match lint_res.evidence with
  | None -> Stdlib.Error lint_res.findings
  | Some evidence ->
      let imported_states =
        List.map (fun (alias, (s : spec)) -> (alias, s.states)) imported_specs
      in
      let spec_hash = Ears.Spec_hash.hash ~imported_states spec in
      let sym = Symbolic.create ~imported_specs spec in
      let ts = Transition_system.create sym in
      (* All invariants proved inductively together form the base inductive
         certificate. *)
      let inductive_inv_ids =
        List.filter_map
          (fun (r : rule) ->
            match r.kind with
            | Ubiquitous _ | StateDriven _ -> (
                match evidence_of evidence r.id with
                | Some (Proved Inductive) -> Some r.id
                | Some (Proved (Strengthened | Spacer) | Bounded _ | Violated) | None -> None)
            | StateForbidEmit _ | EventDriven _ | Temporal _ -> None)
          spec.rules
      in
      let inductive_lemmas st =
        let invs = Symbolic.invariants sym st in
        List.map (fun id -> List.assoc id invs) inductive_inv_ids
      in
      let inductive_cert = Chc.of_lemmas ts inductive_lemmas in
      let known = ref [ inductive_cert ] in
      let deadline = Unix.gettimeofday () +. (float_of_int proof_budget_ms /. 1000.) in
      let left () = max 1 (int_of_float ((deadline -. Unix.gettimeofday ()) *. 1000.)) in
      let safety_rules =
        List.filter_map
          (fun (r : rule) -> Option.map (fun bad -> (r, bad)) (bad_of sym ts r))
          spec.rules
      in
      let rules =
        List.map
          (fun ((r : rule), bad) ->
            let status =
              match evidence_of evidence r.id with
              | Some (Proved Inductive) ->
                  let obligations =
                    Smtlib_export.export_certificate ts ~rule_id:r.id
                      ~assumed:(fun _ -> [])
                      bad inductive_cert
                  in
                  let lemmas = readable_lemmas sym inductive_cert in
                  Proved { how = Inductive; lemmas; obligations }
              | Some (Proved ((Strengthened | Spacer) as how)) -> (
                  let timeout_ms = min proof_timeout_ms (left ()) in
                  match reprove ts ~timeout_ms ~known:!known how bad with
                  | Chc.Proved cert ->
                      let goal st =
                        match r.kind with
                        | Ubiquitous _ | StateDriven _ ->
                            [ List.assoc r.id (Symbolic.invariants sym st) ]
                        | StateForbidEmit _ | EventDriven _ | Temporal _ -> []
                      in
                      let min_cert, assumed =
                        match
                          Chc.minimize ts ~timeout_ms ~inductive:inductive_lemmas ~goal bad cert
                        with
                        | Some m -> (m, fun st -> inductive_lemmas st @ goal st)
                        | None -> (cert, inductive_lemmas)
                      in
                      known := !known @ [ cert ];
                      let obligations =
                        Smtlib_export.export_certificate ts ~rule_id:r.id ~assumed bad min_cert
                      in
                      let lemmas =
                        readable_lemmas sym inductive_cert @ readable_lemmas sym min_cert
                      in
                      Proved { how; lemmas; obligations }
                  | Chc.Reachable _ -> Unproved "Spacer found a counterexample during export"
                  | Chc.Unknown reason -> Unproved ("Spacer could not re-prove: " ^ reason))
              | Some (Bounded k) -> Unproved (Printf.sprintf "bounded to depth %d (not proved)" k)
              | Some Violated -> Unproved "violated"
              | None -> Unproved "no evidence"
            in
            { rule_id = r.id; status })
          safety_rules
      in
      Stdlib.Ok { domain = spec.domain; spec_hash; rules }
