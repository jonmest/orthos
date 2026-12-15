open Ears.Ast
module F = Ears.Finding
module Emap = Ears.Equiv_map
module S = Smt.Symbolic
open Equiv_issue
open Equiv_env
open Equiv_states
open Equiv_steps
open Equiv_safety
open Equiv_decls

type side = Equiv_issue.side = Old | New | Map_file
type issue = Equiv_issue.issue = { side : side; finding : F.finding }

let equivalent = Equiv_issue.equivalent

type t = Equiv_issue.t = {
  issues : issue list;
  basis : string list;
  excluded : string list;
  skipped : bool;
}

(* --- 1, semantically: configuration [where] --- *)

let same_configuration env =
  let x = fresh env env.o "c" in
  let where sym =
    conj env
      (List.filter_map (fun c -> Option.map (S.lower sym x []) c.config_where) (S.spec sym).configs)
  in
  let ranges =
    List.filter_map
      (fun c -> S.typed_value env.o c.config_ty (S.field x c.config_name))
      (S.spec env.o).configs
  in
  if (S.spec env.o).configs <> [] then
    match
      check env ~shown:(List.map snd env.configs)
        (ranges @ [ neg env (Z3.Boolean.mk_iff env.ctx (where env.o) (where env.n)) ])
    with
    | Unsat -> ()
    | Gave_up reason -> gave_up env "the configuration values' where" reason
    | Sat model ->
        let witness = S.read_configs env.o model x in
        let old_allows = holds model (where env.o) in
        let differing =
          List.filter_map
            (fun c ->
              match
                (find_config c.config_name env.o_written, find_config c.config_name env.n_written)
              with
              | Some a, Some b
                when Option.map string_of_expr a.config_where
                     <> Option.map string_of_expr b.config_where ->
                  Some b
              | Some _, Some _ | None, _ | _, None -> None)
            env.n_written.configs
        in
        add env
          (issue ~side:New
             ?line:(Option.map (fun c -> c.config_line) (List.nth_opt differing 0))
             ~witness F.EquivDeclarationMismatch []
             "the configuration values in the witness satisfy the %s spec's `where` but not the %s \
              one's, so `configure` accepts them in one core and refuses them in the other"
             (if old_allows then "old" else "new")
             (if old_allows then "new" else "old"))

(* --- The check --- *)

let check ?(old_imports = []) ?(new_imports = []) ?map old_spec new_spec =
  let emap, map_findings = Emap.resolve ~old_imports ~new_imports ~old_spec ~new_spec map in
  let map_issues = List.map (fun finding -> { side = Map_file; finding }) map_findings in
  let decls = if F.has_errors map_findings then [] else declarations ~map:emap old_spec new_spec in
  let basis = Lint.Z3_check.inductive_basis ~imported_specs:old_imports old_spec in
  let excluded =
    List.filter_map
      (fun (r : rule) ->
        match r.kind with
        | (Ubiquitous _ | StateDriven _) when not (List.mem r.id basis) -> Some r.id
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ | EventDriven _ -> None)
      old_spec.rules
  in
  let issues = map_issues @ decls in
  if F.has_errors (List.map (fun i -> i.finding) issues) then
    { issues; basis; excluded; skipped = true }
  else
    let o, n = S.create_pair ~old_imports ~new_imports old_spec new_spec in
    let ctx = S.context o in
    let base = S.fresh_state o ~tag:"config" in
    let configs =
      List.map (fun c -> (c.config_name, S.field base c.config_name)) (S.spec o).configs
    in
    let env =
      {
        ctx;
        o;
        n;
        o_written = old_spec;
        n_written = new_spec;
        configs;
        basis;
        forward = [];
        reverse = [];
        tags = 0;
        issues = [];
      }
    in
    let env =
      {
        env with
        forward = compile env ~from:o ~into:n ~written:old_spec emap.forward;
        reverse = compile env ~from:n ~into:o ~written:new_spec emap.reverse;
      }
    in
    same_configuration env;
    totality env;
    same_accepted env ~what:"`create`" ~kind:F.EquivInitialMismatch ~accepted_o:creatable
      ~accepted_n:creatable;
    same_accepted env ~what:"`restore`" ~kind:F.EquivRestoreMismatch ~accepted_o:restorable
      ~accepted_n:restorable;
    let events = (S.spec o).events in
    List.iter (fun s -> steps env (event_input env s)) events;
    runtime_safety env events;
    { issues = issues @ List.rev env.issues; basis; excluded; skipped = false }

module Refine = Refine

module Simplify = struct
  include Simplify

  let make_checker imported_specs old_spec new_spec =
    let eq = check ~old_imports:imported_specs ~new_imports:imported_specs old_spec new_spec in
    (equivalent eq, eq.basis)

  let analyze ?(imported_specs = []) ?locked_rules spec =
    Simplify.analyze ~check_equiv:(make_checker imported_specs) ?locked_rules spec

  let apply_safe ?(imported_specs = []) ?locked_rules ?bump ~source spec =
    Simplify.apply_safe ~check_equiv:(make_checker imported_specs) ?locked_rules ?bump ~source spec
end
