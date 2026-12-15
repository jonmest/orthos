open Ears
open Ast
module S = System_ast
module P = Product
module G = Generic
module MP = Migration_plan

type result = { findings : Finding.finding list; evidence : Finding.evidence list }

(* --- The two systems --- *)

(* The system before and after: the same file, with the migrated spec's
   old version, then its new one *)
type systems = {
  old_system : Check.checked;
  new_system : Check.checked;
  alias : string;  (** the import alias of the migrated spec *)
  migrated : string list;  (** the components of that spec *)
  plan : MP.t;
}

let error message = Finding.make Error Finding.MigrationInvariantViolation [] message

let systems (loaded : Load.t) (plan : MP.t) =
  match
    List.find_opt (fun (_, (spec : spec)) -> spec.domain = plan.new_spec.domain) loaded.members
  with
  | None ->
      Error
        [
          error
            (Printf.sprintf "%s imports no version of %s, the spec the migration is for"
               loaded.system.name plan.new_spec.domain);
        ]
  | Some (_, spec) when spec.version <> plan.new_spec.version ->
      Error
        [
          error
            (Printf.sprintf "%s imports %s v%d, but the migration goes to v%d" loaded.system.name
               spec.domain spec.version plan.new_spec.version);
        ]
  | Some (alias, _) -> (
      let old_loaded =
        {
          loaded with
          members =
            List.map
              (fun (a, spec) -> if a = alias then (a, plan.old_spec) else (a, spec))
              loaded.members;
        }
      in
      match (Check.check old_loaded, Check.check loaded) with
      | (Some old_system, _), (Some new_system, _) ->
          Ok
            {
              old_system;
              new_system;
              alias;
              migrated =
                List.filter_map
                  (fun (c : S.component) -> if c.spec_alias = alias then Some c.name else None)
                  loaded.system.components;
              plan;
            }
      | (None, findings), _ ->
          Error
            (error
               (Printf.sprintf "%s does not check with %s v%d, the version stored members have"
                  loaded.system.name plan.old_spec.domain plan.old_spec.version)
            :: Finding.errors findings)
      | _, (None, findings) -> Error (Finding.errors findings))

(* --- The migrated values, as ghost fields of the old product --- *)

(* A migrated instance [c]'s value of a field of the new spec is the
   ghost field [c@new.f]: never set, so any value, and tied to the old
   member by the clause that migrates it *)
let ghost c = c ^ "@new"

(* An enum of the migrated spec that the new version declares otherwise
   (other values, or new) is the new version's under another name; one
   both declare alike is shared, so that a carried field keeps its sort *)
let ours (sys : systems) n = n = sys.alias || String.starts_with ~prefix:(sys.alias ^ ".") n

let changed_enums (sys : systems) =
  let old_enums = sys.old_system.product.base.enums in
  List.filter_map
    (fun (e : enum_decl) ->
      let same (o : enum_decl) = o.enum_name = e.enum_name && o.enum_values = e.enum_values in
      if ours sys e.enum_name && not (List.exists same old_enums) then Some e else None)
    sys.new_system.product.base.enums

let new_enum en = en ^ "@new"

let rec new_ty changed = function
  | TEnum en when List.mem en changed -> TEnum (new_enum en)
  | TSet t -> TSet (new_ty changed t)
  | TMap (k, v) -> TMap (new_ty changed k, new_ty changed v)
  | (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _) as t -> t

(* An expression of the new product, read over the old product with the
   migrated instances' ghost fields: [c.f] of a migrated instance is
   [c@new.f], a changed enum's values the renamed enum's *)
let split name =
  match String.index_opt name '.' with
  | Some i -> Some (String.sub name 0 i, String.sub name i (String.length name - i))
  | None -> None

let to_ghosts ~changed ~instances =
  map_expr (function
    | Var v -> (
        match split v with
        | Some (c, rest) when List.mem c instances -> Var (ghost c ^ rest)
        | Some _ | None -> Var v)
    | EnumLit (en, v) when List.mem en changed -> EnumLit (new_enum en, v)
    | ( IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
      | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
        e)

(* A value the migration computes is of the new version's types *)
let new_literals ~changed =
  map_expr (function
    | EnumLit (en, v) when List.mem en changed -> EnumLit (new_enum en, v)
    | ( IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
      | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Var _ | Call _ ) as e ->
        e)

(* --- The clauses over the old product --- *)

let conj = function
  | [] -> BoolLit true
  | e :: es -> List.fold_left (fun acc x -> BinOp (And, acc, x)) e es

let disj = function
  | [] -> BoolLit false
  | e :: es -> List.fold_left (fun acc x -> BinOp (Or, acc, x)) e es

let implies a b = BinOp (Or, Not a, b)

(* Where a field of the new version gets its value in a clause, as a
   condition on its ghost field *)
let source ~changed (old_c : P.component) inst (f, (src : MP.source)) =
  let g = Var (P.field (ghost inst) f) in
  let old e = new_literals ~changed (P.rename old_c ~env:[] e) in
  match src with
  | Carried -> [ BinOp (Eq, g, Var (P.field inst f)) ]
  | Computed e -> [ BinOp (Eq, g, old e) ]
  | Host p -> [ new_literals ~changed (P.rename old_c ~env:[ (f, g) ] p) ]
  | Empty | Unset -> []

(* The old member migrates by the first clause of its state whose guard
   holds, to the clause's state with the clause's values *)
let migrates (sys : systems) ~changed (old_product : P.t) inst =
  let old_c = P.component old_product inst in
  let status_enum = P.state_enum (P.component sys.new_system.product (P.origin old_c)) in
  let status_enum = if List.mem status_enum changed then new_enum status_enum else status_enum in
  let guard (cl : MP.clause) =
    match cl.guard with Some g -> P.rename old_c ~env:[] g | None -> BoolLit true
  in
  disj
    (List.concat_map
       (fun state ->
         let rec go earlier = function
           | [] -> []
           | (cl : MP.clause) :: rest ->
               conj
                 ((P.in_state old_c state :: guard cl :: List.map (fun e -> Not (guard e)) earlier)
                 @ [
                     BinOp
                       (Eq, Var (P.field (ghost inst) state_field), EnumLit (status_enum, cl.target));
                   ]
                 @ List.concat_map (source ~changed old_c inst) cl.fields)
               :: go (earlier @ [ cl ]) rest
         in
         go [] (List.filter (fun (cl : MP.clause) -> cl.source = state) sys.plan.clauses))
       old_c.spec.states)

(* The migrated instances of a product of the old system, each with its
   population *)
let instances (sys : systems) (product : P.t) =
  List.filter_map
    (fun (c : P.component) ->
      if List.mem (P.origin c) sys.migrated then Some (P.name c, P.origin c) else None)
    product.components

(* The old product with a ghost field for each field of the new version
   of each migrated instance, and the new version's changed enums *)
let with_ghosts (sys : systems) ~changed_decls ~instances (spec : spec) =
  let changed = List.map (fun (e : enum_decl) -> e.enum_name) changed_decls in
  let fields =
    List.concat_map
      (fun (inst, origin) ->
        let new_c = P.component sys.new_system.product origin in
        List.map
          (fun (f, ty) ->
            let ty = if f = state_field then TEnum (P.state_enum new_c) else P.ty_of new_c ty in
            (P.field (ghost inst) f, new_ty changed ty))
          new_c.spec.fields)
      instances
  in
  {
    spec with
    enums =
      spec.enums
      @ List.map (fun (e : enum_decl) -> { e with enum_name = new_enum e.enum_name }) changed_decls;
    fields = spec.fields @ fields;
  }

(* A property of the new system holds of the old system's members once
   migrated: in every state the old system reaches, whatever values the
   migration's host and unset fields take *)
let goal (sys : systems) ~changed (old_product : P.t) ~instances holds =
  let migrated =
    List.map
      (fun (inst, _) ->
        let m = migrates sys ~changed old_product inst in
        if P.is_population (P.component old_product inst) then implies (Var (P.present inst)) m
        else m)
      instances
  in
  implies (conj migrated) (to_ghosts ~changed ~instances:(List.map fst instances) holds)

(* --- Settling --- *)

type subject = { id : string; line : int option }

let guarantees (checked : Check.checked) = List.filter G.is_guarantee (G.properties checked)

let subject_of (checked : Check.checked) (p : G.property) =
  let line =
    match p with
    | G.Invariant i -> Some i.inv.inv_line
    | G.Parent_link { child; _ } ->
        Option.map (fun (c : P.component) -> c.decl.comp_line) (P.find checked.product child)
    | G.Broadcast_handled { rule; _ } | G.Creation_accepted { rule; _ } -> Some rule.line
  in
  { id = G.property_id p; line }

let population_of = function
  | G.Invariant i -> i.pop
  | G.Parent_link { child; _ } -> child
  | G.Broadcast_handled { comp; _ } | G.Creation_accepted { comp; _ } -> comp

let settle_one (sys : systems) ~settle_on ~changed_decls =
  let changed = List.map (fun (e : enum_decl) -> e.enum_name) changed_decls in
  let old_product = sys.old_system.product in
  let instances = instances sys old_product in
  let spec = with_ghosts sys ~changed_decls ~instances (G.spec sys.old_system) in
  settle_on spec
    (List.map
       (fun p ->
         ( subject_of sys.new_system p,
           goal sys ~changed old_product ~instances (G.holds sys.new_system.product p) ))
       (guarantees sys.new_system))
    (G.lemmas old_product @ List.map (G.holds old_product) (guarantees sys.old_system))
  |> List.map (fun (s, v) -> (s, old_product, instances, v))

(* The products an invariant of several members is settled on, one per
   layout, each built from the old system: its product and spec, and the
   goal the new system's invariant is there *)
let layouts (sys : systems) (i : Check.invariant) =
  match i.shape with
  | One | Aggregate _ -> []
  | Two ->
      List.map
        (fun layout ->
          let old_t = Pair.make sys.old_system layout and new_t = Pair.make sys.new_system layout in
          (old_t.product, old_t.spec, Pair.goal new_t i))
        (Pair.layouts sys.old_system.product i.pop)
  | Cap { bound; per_parent } ->
      List.map
        (fun layout ->
          let old_t = Cap.make sys.old_system layout and new_t = Cap.make sys.new_system layout in
          (old_t.product, old_t.spec, Cap.goal new_t i))
        (Cap.layouts sys.old_system.product ~pop:i.pop ~members:(bound + 1) ~per_parent)

let settle_many (sys : systems) ~settle_on ~changed_decls =
  let changed = List.map (fun (e : enum_decl) -> e.enum_name) changed_decls in
  List.filter_map
    (fun (i : Check.invariant) ->
      match layouts sys i with
      | [] -> None
      | products ->
          let verdicts =
            List.map
              (fun (product, spec, new_goal) ->
                let instances = instances sys product in
                let spec = with_ghosts sys ~changed_decls ~instances spec in
                let lemmas =
                  G.lemmas product
                  @ List.concat_map
                      (fun p ->
                        Instances.instantiate product ~pop:(population_of p)
                          (G.holds sys.old_system.product p))
                      (guarantees sys.old_system)
                in
                match
                  settle_on spec [ ((), goal sys ~changed product ~instances new_goal) ] lemmas
                with
                | [ ((), v) ] -> ((product, instances), v)
                | _ -> invalid_arg "Migration.settle_many: one goal has one verdict")
              products
          in
          let (product, instances), v = Lint.combine verdicts in
          Some ({ id = i.inv.inv_id; line = Some i.inv.inv_line }, product, instances, v))
    sys.new_system.invariants

(* --- Findings --- *)

(* A migrated value as the new version writes it: a state by its name, a
   changed enum's value under the enum's own name *)
let rec shown ~status (v : Finding.value) =
  match v with
  | Enum (_, s) when status -> s
  | Enum (en, s) ->
      let n = String.length "@new" in
      let en =
        if String.ends_with ~suffix:"@new" en then String.sub en 0 (String.length en - n) else en
      in
      Finding.string_of_value (Enum (en, s))
  | Set xs -> "{" ^ String.concat ", " (List.map (shown ~status:false) xs) ^ "}"
  | Int _ | Bool _ | String _ | State _ | Map _ | Opaque _ -> Finding.string_of_value v

(* What the members on the path migrate to, at its end *)
let migrated_to (product : P.t) instances (path : Finding.counterexample) =
  let last = match List.rev path.steps with s :: _ -> s.state | [] -> path.initial in
  List.filter_map
    (fun (inst, origin) ->
      let present =
        (not (P.is_population (P.component product inst)))
        || List.assoc_opt (P.present inst) last = Some (Finding.Bool true)
      in
      let prefix = ghost inst ^ "." in
      let values =
        List.filter_map
          (fun (name, v) ->
            if String.starts_with ~prefix name then
              Some
                (let f =
                   String.sub name (String.length prefix) (String.length name - String.length prefix)
                 in
                 Printf.sprintf "%s = %s" f (shown ~status:(f = state_field) v))
            else None)
          last
      in
      let who =
        match List.assoc_opt (P.key inst) path.initial with
        | Some k when P.is_population (P.component product inst) ->
            Printf.sprintf "%s[%s]" origin (Finding.string_of_value k)
        | Some _ | None -> origin
      in
      if present && values <> [] then
        Some (Printf.sprintf "%s migrates to %s" who (String.concat ", " values))
      else None)
    instances

let finding ~depth ~require_proof (sys : systems) (subject, product, instances, verdict) =
  let ids = [ subject.id ] and line = subject.line in
  let what =
    Printf.sprintf "%s v%d -> v%d" sys.plan.name sys.plan.old_spec.version sys.plan.new_spec.version
  in
  match (verdict : Lint.verdict) with
  | Proved _ -> None
  | Violated path ->
      Some
        (Finding.make ?line ~counterexample:(Witness.render product path) Error
           Finding.MigrationInvariantViolation ids
           (Printf.sprintf
              "migrating the stored members of %s (%s) breaks %s: the old system reaches this \
               state, and %s"
              (String.concat ", " sys.migrated) what subject.id
              (String.concat "; " (migrated_to product instances path))))
  | Bounded reason ->
      Some
        (Finding.make ?line
           (if require_proof then Error else Warning)
           Finding.MigrationInvariantViolation ids
           (Printf.sprintf "%s keeps %s for the stored members of %s %s, but not proved: %s" what
              subject.id (String.concat ", " sys.migrated) (Smt.Safety.bound depth) reason))

let check ?(depth = Smt.Bmc.default_depth) ?(timeout_ms = Smt.Chc.default_timeout_ms)
    ?(budget_ms = Smt.Chc.default_budget_ms) ?(require_proof = false) loaded plan =
  match systems loaded plan with
  | Error findings -> { findings; evidence = [] }
  | Ok sys
    when not
           (Anonymous.is_none (Anonymous.plan sys.old_system)
           && Anonymous.is_none (Anonymous.plan sys.new_system)) ->
      (* Members the proof does not track would need migrating too *)
      {
        findings =
          [
            Finding.make
              (if require_proof then Error else Warning)
              Finding.MigrationInvariantViolation
              (List.map (fun (i : Check.invariant) -> i.inv.inv_id) sys.new_system.invariants)
              "migrate check --system does not settle a system whose rules step a member together \
               with its parent or a singleton, or whose invariants count or sum members: its \
               proofs follow members they do not track, which the migration would change too. Lint \
               the new system, and check the migration of the member spec on its own";
          ];
        evidence = [];
      }
  | Ok sys ->
      let started = Unix.gettimeofday () in
      let settle_on spec goals lemmas =
        let spent = int_of_float ((Unix.gettimeofday () -. started) *. 1000.) in
        Lint.settle_on ~depth ~timeout_ms ~budget_ms:(max 1 (budget_ms - spent)) spec goals lemmas
      in
      let changed_decls = changed_enums sys in
      let verdicts =
        settle_one sys ~settle_on ~changed_decls @ settle_many sys ~settle_on ~changed_decls
      in
      (* A configuration value the migration changes is read with its old
         value: the invariants that read it are not settled for the new one *)
      let config_warning =
        match plan.config_changes with
        | [] -> []
        | changes ->
            [
              Finding.make Warning Finding.MigrationInvariantViolation
                (List.map (fun (c : MP.config_change) -> c.change_id) changes)
                (Printf.sprintf
                   "the system's invariants are settled with the configuration values before the \
                    migration; the change of %s is not taken into account"
                   (String.concat ", " (List.map (fun (c : MP.config_change) -> c.config) changes)));
            ]
      in
      {
        findings = config_warning @ List.filter_map (finding ~depth ~require_proof sys) verdicts;
        evidence =
          List.map
            (fun (s, _, _, (v : Lint.verdict)) ->
              {
                Finding.subject = Rule s.id;
                level =
                  (match v with
                  | Proved how -> Finding.Proved how
                  | Violated _ -> Finding.Violated
                  | Bounded _ -> Finding.Bounded depth);
              })
            verdicts;
      }
