(* The checks of a migration: M1-M3 as safety properties of the old
   transition system, each settled from one step (inductive) to bounded
   model checking and Spacer *)

open Ears.Ast
open Smt
module F = Ears.Finding
module P = Ears.Migration_plan
module Mm = Map
module Continuation = Continuation

type subject =
  | Totality of string
  | Preservation of { state : string; clause : string; rule : string }
  | Continuation of F.subject

type evidence = { subject : subject; level : F.level }

type result = {
  findings : F.finding list;
  evidence : evidence list;
  continued_from : Continuation.origin;
}

let describe_level : F.level -> string = function
  | Proved Inductive -> "proved (inductive)"
  | Proved Strengthened -> "proved (inferred lemmas)"
  | Proved Spacer -> "proved (spacer)"
  | Bounded 0 -> "bounded (one step)"
  | Bounded k -> Printf.sprintf "bounded (depth %d)" k
  | Violated -> "violated"

(* --- One step --- *)

type answer = Sat of Z3.Model.model | Unsat | Gave_up of string

(* What the one-step query could not establish, as a safety property of
   the old transition system: a reachable state where [bad] holds *)
type property =
  | Unmapped of { state : string; clauses : P.clause list }
  | Overlap of { state : string; first : P.clause; second : P.clause }
  | Applies of { state : string; clause : P.clause }
      (** whether a clause that some valid state reaches is reached *)
  | Breaks of { state : string; clause : P.clause; rule : string }
  | Out_of_range of { state : string; clause : P.clause; field : string; named : named }
      (** the clause gives a field of a range type a value outside it *)
  | Ends_holding of { resource : string; clauses : P.clause list }
      (** the clauses (into terminal states of the new spec) end the lifecycle of an entity that
          holds a unit of the resource *)
  | Old_lifecycle_holds of string
      (** an old entity ends its lifecycle holding a unit of the resource: only for the certificate,
          which bounds what old entities hold (when one does, its clause into a terminal state
          reports it) *)

(* What a path's model shows: the old entity at its end, and the clause
   that applies to it *)
type reading = { fields : F.witness; clause : P.clause option }

type pending = {
  property : property;
  bad : Chc.bad;
  one_step : F.witness option;  (** a valid old state where [bad] holds *)
  gave_up : string option;  (** why the one-step query has no answer *)
}

(* A check's outcome: settled by the one-step query, or a property for
   the engines *)
type entry = Done of F.finding list * evidence option | Open of pending

type settings = {
  depth : int;
  require_proof : bool;
  under : string -> string;
      (** for a rule of the new spec, [" under the new c (CFG-01: P)"] when it reads a configuration
          value the migration changes *)
}

(* What a rule of the new spec reads of the configuration values the
   migration changes, as a phrase *)
let under_changes (plan : P.t) id =
  match List.find_opt (fun (r : rule) -> r.id = id) plan.new_spec.rules with
  | None -> ""
  | Some rule -> (
      let reads =
        match rule.kind with
        | Ubiquitous { predicate; _ } | StateDriven { predicate; _ } ->
            expr_vars [] (Ears.Elaborate.expr plan.new_spec predicate)
        | StateForbidEmit _ | Temporal _ | EventDriven _ -> []
      in
      match
        List.filter (fun (c : P.config_change) -> List.mem c.config reads) plan.config_changes
      with
      | [] -> ""
      | changes ->
          Printf.sprintf " under the new %s"
            (String.concat " and "
               (List.map
                  (fun (c : P.config_change) ->
                    Printf.sprintf "%s (%s: %s)" c.config c.change_id (string_of_expr c.after))
                  changes)))

let migrated_tag (c : P.clause) = "m3:" ^ c.id

(* What a range obligation is about, as evidence reads it: "pct in
   Percent (0..100)" *)
let range_subject field named = Printf.sprintf "%s in %s" field (describe_named named)

(* The rules of the new spec that apply in the clause's target *)
let applying (spec : spec) (c : P.clause) =
  List.filter
    (fun (rule : rule) ->
      match rule.kind with
      | Ubiquitous _ -> true
      | StateDriven { state; _ } -> state = c.target
      | StateForbidEmit _ | Temporal _ | EventDriven _ -> false)
    spec.rules

(* Per resource: no entity the migration puts into a terminal state of
   the new spec holds a unit of it. The units are counted along the old
   version's paths with the new spec's declarations ({!Map}),
   so this needs paths: no one-step query. A proof's certificate tells M5
   what migrated entities can hold. *)
let ends_holding map =
  let plan = Mm.plan map in
  let o = Mm.old_sym map and n = Mm.new_sym map in
  let ctx = Mm.context map in
  let holding st resource =
    Z3.Arithmetic.mk_gt ctx (Symbolic.held st resource) (Z3.Arithmetic.Integer.mk_numeral_i ctx 0)
  in
  let entry property bad =
    Open { property; bad = Chc.Bad_state bad; one_step = None; gave_up = None }
  in
  let into_terminal =
    List.filter
      (fun (c : P.clause) -> List.mem c.target (terminal_states (Symbolic.spec n)))
      plan.clauses
  in
  let old_terminal = terminal_states (Symbolic.spec o) in
  List.concat_map
    (fun resource ->
      (match old_terminal with
        | [] -> []
        | _ :: _ ->
            [
              entry (Old_lifecycle_holds resource) (fun st ->
                  Z3.Boolean.mk_and ctx
                    [
                      holding st resource;
                      Z3.Boolean.mk_or ctx (List.map (Symbolic.in_state o st) old_terminal);
                    ]);
            ])
      @
      match into_terminal with
      | [] -> []
      | clauses ->
          [
            entry
              (Ends_holding { resource; clauses })
              (fun st ->
                Z3.Boolean.mk_and ctx
                  [ holding st resource; Z3.Boolean.mk_or ctx (List.map (Mm.fires map st) clauses) ]);
          ])
    (Symbolic.resources n)

(* The one-step queries of a migration, all over one symbolic old state [s] *)
type one_step = {
  map : Mm.t;
  n : Symbolic.t;
  ctx : Z3.context;
  s : Symbolic.state;
  valid : Z3.Expr.expr list;  (** [s] is a state the old invariants admit *)
  shown : Z3.Expr.expr list;  (** witnesses keep the old fields small *)
}

let make_one_step map =
  let o = Mm.old_sym map in
  let s = Symbolic.fresh_state o ~tag:"" in
  let valid = Mm.valid o s in
  let shown =
    List.concat_map
      (fun (f, ty) -> if is_shown_in_full ty then Symbolic.field_terms s f else [])
      (Symbolic.spec o).fields
  in
  { map; n = Mm.new_sym map; ctx = Mm.context map; s; valid; shown }

let solve q constraints =
  let solver = Minimal.solver q.ctx in
  Symbolic.add q.n solver constraints;
  match Z3.Solver.check solver [] with
  | UNSATISFIABLE -> Unsat
  | UNKNOWN -> Gave_up (Z3.Solver.get_reason_unknown solver)
  | SATISFIABLE -> (
      match (Minimal.model q.n constraints ~shown:q.shown, Z3.Solver.get_model solver) with
      | Some m, _ | None, Some m -> Sat m
      | None, None -> Gave_up "no model")

let neg q = Z3.Boolean.mk_not q.ctx
let conj q = Z3.Boolean.mk_and q.ctx

(* The property, opened when the one-step query has a witness or no answer *)
let open_if answer property bad ~on_unsat ~witness =
  match answer with
  | Unsat -> on_unsat
  | Sat model -> [ Open { property; bad; one_step = Some (witness model); gave_up = None } ]
  | Gave_up reason -> [ Open { property; bad; one_step = None; gave_up = Some reason } ]

(* M1: every entity the old invariants admit in [state] is matched by a clause *)
let totality_entries q state clauses =
  let in_state st name = Symbolic.in_state (Mm.old_sym q.map) st name in
  let uncovered st =
    conj q
      [ in_state st state; neg q (Z3.Boolean.mk_or q.ctx (List.map (Mm.guard q.map st) clauses)) ]
  in
  open_if
    (solve q (q.valid @ [ uncovered q.s ]))
    (Unmapped { state; clauses })
    (Chc.Bad_state uncovered)
    ~witness:(fun model -> Mm.read_old q.map model q.s)
    ~on_unsat:
      [
        Done
          ( (match clauses with
            | [] ->
                [
                  F.make ~state F.Note F.MigrationUnmappedState []
                    (Printf.sprintf
                       "%s is not a state of the new spec and no clause maps it, but no entity the \
                        old invariants admit is in it, so it needs none"
                       state);
                ]
            | _ :: _ -> []),
            Some { subject = Totality state; level = Proved Inductive } );
      ]

(* M2: no two clauses of [state] match the same entity *)
let overlap_entries q state clauses =
  let in_state st name = Symbolic.in_state (Mm.old_sym q.map) st name in
  let rec pairs = function [] -> [] | c :: rest -> List.map (fun d -> (c, d)) rest @ pairs rest in
  let both a b st = conj q [ in_state st state; Mm.guard q.map st a; Mm.guard q.map st b ] in
  List.concat_map
    (fun ((a : P.clause), (b : P.clause)) ->
      open_if
        (solve q (q.valid @ [ both a b q.s ]))
        (Overlap { state; first = a; second = b })
        (Chc.Bad_state (both a b))
        ~witness:(fun model -> Mm.read_old q.map model q.s)
        ~on_unsat:[])
    (pairs clauses)

(* M2: every explicit clause of [state] applies to some entity *)
let dead_entries q state clauses =
  let in_state st name = Symbolic.in_state (Mm.old_sym q.map) st name in
  List.concat_map
    (fun (c : P.clause) ->
      if c.implicit then []
      else
        match solve q (q.valid @ [ Mm.fires q.map q.s c ]) with
        | Sat _ | Gave_up _ ->
            [
              Open
                {
                  property = Applies { state; clause = c };
                  bad = Chc.Bad_state (fun st -> Mm.fires q.map st c);
                  one_step = None;
                  gave_up = None;
                };
            ]
        | Unsat ->
            [
              Done
                ( [
                    F.make ?line:c.line ~state F.Warning F.MigrationDeadClause [ c.id ]
                      (Printf.sprintf "%s never applies: %s" c.id
                         (match
                            solve q (q.valid @ [ in_state q.s state; Mm.guard q.map q.s c ])
                          with
                         | Unsat | Gave_up _ ->
                             "no entity of " ^ state
                             ^ " the old invariants admit satisfies its guard"
                         | Sat _ ->
                             "every entity of " ^ state
                             ^ " it matches is matched by an earlier clause"));
                  ],
                  None );
            ])
    clauses

(* The fields of a range type the clause gives a value: a carried one too, as the old version's
   range may be wider *)
let ranged q (c : P.clause) =
  List.filter_map
    (fun (f, src) ->
      match (src, List.assoc_opt f (Symbolic.spec q.n).fields) with
      | (P.Carried | Computed _ | Host _), Some (TNamed ({ named_range = Some _; _ } as named)) ->
          Some (f, named)
      | ( (P.Carried | Computed _ | Host _ | Empty | Unset),
          ( Some (TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _)
          | None ) ) ->
          None)
    c.fields

(* M3: the clause gives a field of a range type a value inside the range *)
let in_range q state (c : P.clause) field named =
  let outside st =
    let m, assumed = Mm.migrated q.map st ~tag:(migrated_tag c) c in
    let value = Symbolic.field m field in
    let fits = Option.get (Symbolic.typed_value q.n (TNamed named) value) in
    conj q ((Mm.fires q.map st c :: assumed) @ [ neg q fits ])
  in
  let subject = Preservation { state; clause = c.id; rule = range_subject field named } in
  open_if
    (solve q (q.valid @ [ outside q.s ]))
    (Out_of_range { state; clause = c; field; named })
    (Chc.Bad_state outside)
    ~witness:(fun model ->
      let m, _ = Mm.migrated q.map q.s ~tag:(migrated_tag c) c in
      Mm.read_old q.map model q.s @ Mm.read_new q.map model c m)
    ~on_unsat:[ Done ([], Some { subject; level = Proved Inductive }) ]

(* M3: the state a clause makes satisfies each rule of the new spec that applies in its target *)
let preservation_entries q state clauses =
  List.concat_map
    (fun (c : P.clause) ->
      if not (List.mem c.target (Symbolic.spec q.n).states) then []
      else
        List.concat_map
          (fun (rule : rule) ->
            let breaks st =
              let m, assumed = Mm.migrated q.map st ~tag:(migrated_tag c) c in
              conj q
                ((Mm.fires q.map st c :: assumed)
                @ [ neg q (List.assoc rule.id (Symbolic.invariants q.n m)) ])
            in
            open_if
              (solve q (q.valid @ [ breaks q.s ]))
              (Breaks { state; clause = c; rule = rule.id })
              (Chc.Bad_state breaks)
              ~witness:(fun model ->
                let m, _ = Mm.migrated q.map q.s ~tag:(migrated_tag c) c in
                Mm.read_old q.map model q.s @ Mm.read_new q.map model c m)
              ~on_unsat:
                [
                  Done
                    ( [],
                      Some
                        {
                          subject = Preservation { state; clause = c.id; rule = rule.id };
                          level = Proved Inductive;
                        } );
                ])
          (applying (Symbolic.spec q.n) c)
        @ List.concat_map (fun (field, named) -> in_range q state c field named) (ranged q c))
    clauses

let one_step_entries map =
  let plan = Mm.plan map in
  let q = make_one_step map in
  List.concat_map
    (fun state ->
      let clauses = P.clauses_of plan state in
      let totality = totality_entries q state clauses in
      let overlaps = overlap_entries q state clauses in
      let dead = dead_entries q state clauses in
      let preservation = preservation_entries q state clauses in
      totality @ overlaps @ dead @ preservation)
    plan.old_spec.states
  @ ends_holding map

(* --- Settling with paths and proofs --- *)

let deeper_note deeper = if deeper then "; found by Spacer, longer than the bounded search" else ""
let ids clauses = List.map (fun (c : P.clause) -> c.id) clauses

(* What a property's one-step witness shows, and why the engines did not
   settle it *)
let unsettled settings (p : pending) reason =
  let searched =
    if settings.depth > 0 then
      Printf.sprintf ", but no path of up to %s reaches such an entity"
        (Triage.steps settings.depth)
    else ""
  in
  let one_step =
    match p.gave_up with
    | Some why -> Printf.sprintf "Z3 gave up on the one-step check (%s)" why
    | None -> "the witness satisfies every invariant of the old spec"
  in
  Printf.sprintf "%s%s, and %s" one_step searched reason

let settled_unmapped settings (p : pending) (verdict : reading Safety.verdict) ~level ~witness state
    (clauses : P.clause list) =
  let evidence = Some { subject = Totality state; level } in
  let head =
    match clauses with
    | [] -> Printf.sprintf "%s is not a state of the new spec, and no clause maps it" state
    | _ :: _ ->
        Printf.sprintf "no clause of %s (%s) matches this entity" state
          (String.concat ", " (ids clauses))
  in
  match verdict with
  | Violated { path; reading; deeper } ->
      ( [
          F.make ~witness:reading.fields ~counterexample:path ~state F.Error
            F.MigrationUnmappedState (ids clauses)
            (Printf.sprintf "%s, which the old spec reaches (counterexample below%s)" head
               (deeper_note deeper));
        ],
        evidence )
  | Proved _ -> (
      match clauses with
      | [] ->
          ( [
              F.make ~state F.Note F.MigrationUnmappedState []
                (Printf.sprintf
                   "%s is not a state of the new spec and no clause maps it, but Spacer proves \
                    that no entity of the old spec can be in it, so it needs none"
                   state);
            ],
            evidence )
      | _ :: _ -> ([], evidence))
  | Bounded reason ->
      ( [
          F.make ?witness ~state F.Error F.MigrationUnmappedState (ids clauses)
            (Printf.sprintf
               "%s (%s): stored entities may be beyond any bound, so only a proof that none can be \
                there exempts them"
               head (unsettled settings p reason));
        ],
        evidence )

let settled_overlap settings (p : pending) (verdict : reading Safety.verdict) ~witness state
    (a : P.clause) (b : P.clause) =
  let head =
    Printf.sprintf "%s and %s both match this entity of %s; %s applies, as the first" a.id b.id
      state a.id
  in
  match verdict with
  | Violated { path; reading; deeper } ->
      ( [
          F.make ~witness:reading.fields ~counterexample:path ?line:b.line ~state F.Warning
            F.MigrationOverlap [ a.id; b.id ]
            (Printf.sprintf "%s (the old spec reaches it: counterexample below%s)" head
               (deeper_note deeper));
        ],
        None )
  | Proved _ -> ([], None)
  | Bounded reason ->
      ( [
          F.make ?witness ?line:b.line ~state F.Note F.MigrationOverlap [ a.id; b.id ]
            (Printf.sprintf "%s (%s)" head (unsettled settings p reason));
        ],
        None )

let settled_applies (verdict : reading Safety.verdict) state (c : P.clause) =
  match verdict with
  | Violated _ | Bounded _ -> ([], None)
  | Proved _ ->
      ( [
          F.make ?line:c.line ~state F.Warning F.MigrationDeadClause [ c.id ]
            (Printf.sprintf
               "%s never applies to an entity the old spec can reach: Spacer proves that no \
                reachable entity of %s matches it past the earlier clauses"
               c.id state);
        ],
        None )

let settled_breaks settings (p : pending) (verdict : reading Safety.verdict) ~level ~witness state
    (c : P.clause) rule =
  let evidence = Some { subject = Preservation { state; clause = c.id; rule }; level } in
  let head =
    Printf.sprintf "%s migrates this entity of %s to %s, where it breaks %s%s" c.id state c.target
      rule (settings.under rule)
  in
  match verdict with
  | Violated { path; reading; deeper } ->
      ( [
          F.make ~witness:reading.fields ~counterexample:path ?line:c.line ~state F.Error
            F.MigrationInvariantViolation [ c.id; rule ]
            (Printf.sprintf "%s: violated, the old spec reaches the entity (counterexample below%s)"
               head (deeper_note deeper));
        ],
        evidence )
  | Proved _ -> ([], evidence)
  | Bounded reason ->
      let severity, demand =
        if settings.require_proof then (F.Error, "; --require-proof needs a proof")
        else (F.Warning, "")
      in
      ( [
          F.make ?witness ?line:c.line ~state severity F.MigrationInvariantViolation [ c.id; rule ]
            (Printf.sprintf "%s (%s)%s" head (unsettled settings p reason) demand);
        ],
        evidence )

let settled_out_of_range settings (p : pending) (verdict : reading Safety.verdict) ~level ~witness
    state (c : P.clause) field named =
  let evidence =
    Some
      { subject = Preservation { state; clause = c.id; rule = range_subject field named }; level }
  in
  let head =
    Printf.sprintf
      "%s migrates this entity of %s to %s with %s outside %s, so the generated restore refuses \
       it; add a clause for the values that do not fit, or keep the wider range"
      c.id state c.target field (describe_named named)
  in
  match verdict with
  | Violated { path; reading; deeper } ->
      ( [
          F.make ~witness:reading.fields ~counterexample:path ?line:c.line ~state F.Error
            F.MigrationRangeViolation [ c.id ]
            (Printf.sprintf "%s: violated, the old spec reaches the entity (counterexample below%s)"
               head (deeper_note deeper));
        ],
        evidence )
  | Proved _ -> ([], evidence)
  | Bounded reason ->
      let severity, demand =
        if settings.require_proof then (F.Error, "; --require-proof needs a proof")
        else (F.Warning, "")
      in
      ( [
          F.make ?witness ?line:c.line ~state severity F.MigrationRangeViolation [ c.id ]
            (Printf.sprintf "%s (%s)%s" head (unsettled settings p reason) demand);
        ],
        evidence )

let settled_ends_holding (verdict : reading Safety.verdict) ~level resource =
  let evidence = Some { subject = Continuation (Obligation resource); level } in
  match verdict with
  | Violated { path; reading; deeper } ->
      let clause_ids, line, state, target =
        match reading.clause with
        | Some c -> ([ c.id ], c.line, Some c.source, c.target)
        | None -> ([], None, None, "a terminal state")
      in
      ( [
          F.make ~witness:reading.fields ~counterexample:path ?line ?state F.Error
            F.MigrationReachesViolation clause_ids
            (Printf.sprintf
               "the migration ends this entity's lifecycle in %s while it holds a unit of %s, \
                which its history acquired under the old version and did not release (the old \
                spec's path below%s); release it before migrating such entities, or migrate them \
                to a state where the new version releases it"
               target resource (deeper_note deeper));
        ],
        evidence )
  | Proved _ | Bounded _ -> ([], evidence)

let settled settings (p : pending) (verdict : reading Safety.verdict) :
    F.finding list * evidence option =
  let level = Safety.level ~depth:settings.depth verdict in
  let witness = p.one_step in
  match p.property with
  | Unmapped { state; clauses } -> settled_unmapped settings p verdict ~level ~witness state clauses
  | Overlap { state; first = a; second = b } ->
      settled_overlap settings p verdict ~witness state a b
  | Applies { state; clause = c } -> settled_applies verdict state c
  | Breaks { state; clause = c; rule } ->
      settled_breaks settings p verdict ~level ~witness state c rule
  | Out_of_range { state; clause = c; field; named } ->
      settled_out_of_range settings p verdict ~level ~witness state c field named
  | Ends_holding { resource; _ } -> settled_ends_holding verdict ~level resource
  | Old_lifecycle_holds _ -> ([], None)

(* The weaker of two levels of evidence for one subject *)
let weaker (a : F.level) (b : F.level) =
  match (a, b) with
  | Violated, _ | _, Violated -> F.Violated
  | Bounded x, Bounded y -> Bounded (min x y)
  | (Bounded _ as l), Proved _ | Proved _, (Bounded _ as l) -> l
  | Proved _, Proved _ -> a

let check ?(old_imports = []) ?(new_imports = []) ?(depth = Bmc.default_depth)
    ?(proof_timeout_ms = Chc.default_timeout_ms)
    ?(proof_budget_ms = Lint.Z3_check.default_proof_budget_ms) ?(require_proof = false) (plan : P.t)
    =
  let map = Mm.create ~old_imports ~new_imports plan in
  let settings = { depth; require_proof; under = under_changes plan } in
  let budget = Safety.budget proof_budget_ms in
  let entries = one_step_entries map in
  let pending = List.filter_map (function Open p -> Some p | Done _ -> None) entries in
  let read (p : pending) model st =
    match p.property with
    | Breaks { clause = c; _ } | Out_of_range { clause = c; _ } ->
        let m, _ = Mm.migrated map st ~tag:(migrated_tag c) c in
        { fields = Mm.read_old map model st @ Mm.read_new map model c m; clause = Some c }
    | Ends_holding _ -> { fields = Mm.read_old map model st; clause = Mm.clause_in map model st }
    | Unmapped _ | Overlap _ | Applies _ | Old_lifecycle_holds _ ->
        { fields = Mm.read_old map model st; clause = None }
  in
  let verdicts =
    Safety.settle (Mm.old_ts map) ~depth ~timeout_ms:proof_timeout_ms ~budget ~read
      (List.map (fun p -> (p, p.bad)) pending)
  in
  let outcomes =
    List.map
      (function
        | Done (findings, evidence) -> (findings, evidence)
        | Open p -> settled settings p (List.assq p verdicts))
      entries
  in
  (* --- M5: from the migrated entities, with every inductive invariant of
     the old version Spacer found --- *)
  let certificates =
    List.filter_map
      (fun (_, (v : reading Safety.verdict)) ->
        match v with
        | Proved { certificate; _ } -> Some certificate
        | Violated _ | Bounded _ -> None)
      verdicts
  in
  let continuation =
    Continuation.check map ~certificates ~depth ~timeout_ms:proof_timeout_ms ~budget ~require_proof
  in
  let in_flight = In_flight.check map ~depth in
  let host_notes =
    List.map
      (fun ((c : P.clause), field, p) ->
        F.make ?line:c.line ~state:c.source F.Note F.MigrationHostAssumption [ c.id ]
          (Printf.sprintf "%s takes %s from the shell, assuming only: %s" c.id field
             (string_of_expr p)))
      (P.host_values plan)
  in
  {
    findings = List.concat_map fst outcomes @ continuation.findings @ in_flight @ host_notes;
    evidence =
      (* An obligation's level for migrated entities is the weaker of the
         migration's own (M5 at migration time) and the continuation's *)
      (let checks = List.filter_map snd outcomes in
       let at_migration subject =
         List.find_map
           (fun e -> if e.subject = Continuation subject then Some e.level else None)
           checks
       in
       List.filter
         (fun e ->
           match e.subject with Continuation _ -> false | Totality _ | Preservation _ -> true)
         checks
       @ List.map
           (fun (subject, level) ->
             {
               subject = Continuation subject;
               level = (match at_migration subject with Some l -> weaker l level | None -> level);
             })
           continuation.evidence);
    continued_from = continuation.origin;
  }
