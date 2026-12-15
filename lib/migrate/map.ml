open Ears.Ast
open Smt
module P = Ears.Migration_plan
module Ts = Transition_system

(* A clause with its expressions elaborated (named predicates expanded),
   as the queries read them *)
type lowered = { guard : expr option; fields : (string * P.source) list }

type t = {
  plan : P.t;
  o : Symbolic.t;
  n : Symbolic.t;
  o_ts : Ts.t;
  n_ts : Ts.t;
  lowered : (string * lowered) list;  (** by clause ID *)
}

let create ?(old_imports = []) ?(new_imports = []) (plan : P.t) =
  let o, n =
    Symbolic.create_pair ~old_imports ~new_imports ~obligations:true
      ~config_changes:
        (List.map (fun (c : P.config_change) -> (c.config, c.before, c.after)) plan.config_changes)
      plan.old_spec plan.new_spec
  in
  let elaborate = Ears.Elaborate.expr plan.old_spec in
  let lower (c : P.clause) =
    ( c.id,
      {
        guard = Option.map elaborate c.guard;
        fields =
          List.map
            (fun (f, (source : P.source)) ->
              ( f,
                match source with
                | Computed e -> P.Computed (elaborate e)
                | Host p -> P.Host (elaborate p)
                | (Carried | Empty | Unset) as same -> same ))
            c.fields;
      } )
  in
  { plan; o; n; o_ts = Ts.create o; n_ts = Ts.create n; lowered = List.map lower plan.clauses }

let plan t = t.plan
let context t = Symbolic.context t.o
let old_sym t = t.o
let new_sym t = t.n
let old_ts t = t.o_ts
let new_ts t = t.n_ts
let valid sym st = Symbolic.domain_axioms sym st @ List.map snd (Symbolic.invariants sym st)

let lowered t (c : P.clause) =
  match List.assoc_opt c.id t.lowered with
  | Some l -> l
  | None ->
      invalid_arg
        ("Migration_map.lowered: clause " ^ c.id
       ^ " was not lowered, and every clause of the plan is")

(* --- Clauses --- *)

(* A guard reads a changed configuration value's new value *)
let guard t st c =
  match (lowered t c).guard with
  | Some g -> Symbolic.lower t.o st (Symbolic.new_config_values t.n) g
  | None -> Z3.Boolean.mk_true (context t)

let matches t st (c : P.clause) =
  Z3.Boolean.mk_and (context t) [ Symbolic.in_state t.o st c.source; guard t st c ]

let fires t st (c : P.clause) =
  let rec earlier = function
    | [] -> []
    | (d : P.clause) :: rest -> if d.id = c.id then [] else d :: earlier rest
  in
  let ctx = context t in
  Z3.Boolean.mk_and ctx
    (matches t st c
    :: List.map
         (fun d -> Z3.Boolean.mk_not ctx (guard t st d))
         (earlier (P.clauses_of t.plan c.source)))

let migrated t st ~tag (c : P.clause) =
  let m, assumed =
    Symbolic.migrate ~old_spec:t.o t.n st ~tag ~target:c.target (lowered t c).fields
  in
  (* Both versions count the same resources *)
  ( List.fold_left (fun m r -> Symbolic.set_held m r (Symbolic.held st r)) m (Symbolic.resources t.n),
    assumed )

let image t ?clauses ~assumed ~tag ~origin s =
  let ctx = context t in
  let clauses = Option.value clauses ~default:t.plan.clauses in
  Z3.Boolean.mk_and ctx
    (valid t.o origin @ assumed origin
    @ [
        Z3.Boolean.mk_or ctx
          (List.map
             (fun (c : P.clause) ->
               let m, ensures = migrated t origin ~tag:(tag ^ ":" ^ c.id) c in
               Z3.Boolean.mk_and ctx ((fires t origin c :: ensures) @ [ Symbolic.equal t.n s m ]))
             clauses);
      ])

(* The first clause (in plan order, so in order within each old state)
   whose state and guard match decides *)
let mapped_status t st =
  let ctx = context t in
  List.fold_right
    (fun (c : P.clause) rest ->
      Z3.Boolean.mk_ite ctx (matches t st c) (Symbolic.state_value t.n c.target) rest)
    t.plan.clauses
    (Z3.Arithmetic.Integer.mk_numeral_i ctx (-1))

let holds model z =
  match Z3.Model.eval model z true with Some v -> Z3.Boolean.is_true v | None -> false

let clause_in t model st = List.find_opt (fun c -> holds model (fires t st c)) t.plan.clauses

(* --- Witnesses --- *)

let read_old t model st =
  List.filter_map
    (fun ((f, ty) as field) ->
      if is_shown_in_full ty then Some (f, Symbolic.read_field t.o model st ~candidates:[] field)
      else None)
    (Symbolic.spec t.o).fields

let read_new t model (c : P.clause) m =
  ("new status", Ears.Finding.State c.target)
  :: List.filter_map
       (fun (name, value) ->
         Option.map
           (fun (d : Ears.Ast.config_decl) ->
             ("new " ^ name, Symbolic.read_value t.n model d.config_ty value))
           (find_config name (Symbolic.spec t.n)))
       (Symbolic.new_config_values t.n)
  @ List.filter_map
      (fun (f, (source : P.source)) ->
        let ty = List.assoc f (Symbolic.spec t.n).fields in
        match source with
        (* A carried field shows as the old one; an unset one has no value *)
        | Carried | Unset -> None
        | Computed _ | Host _ | Empty ->
            if is_shown_in_full ty then
              Some ("new " ^ f, Symbolic.read_field t.n model m ~candidates:[] (f, ty))
            else None)
      c.fields

(* --- Continuing from migrated entities --- *)

type origin = {
  clause : P.clause option;
  fields : Ears.Finding.witness;
  path : Ears.Finding.counterexample;
}

type continuation = { searched : Ts.t; proved : Ts.t; origin : Z3.Model.model -> origin }

let continue_from t ?clauses ?since ~depth ~assumed ~admitted () =
  let ctx = context t in
  let origin = Symbolic.fresh_state t.o ~tag:"origin" in
  (* The paths of the old spec of up to [depth] steps, one of whose
     states is the origin *)
  let olds =
    Array.init (depth + 1) (fun i -> Symbolic.fresh_state t.o ~tag:(Printf.sprintf "old%d" i))
  in
  let steps = Array.init depth (fun i -> Ts.fresh_step t.o_ts ~tag:(Printf.sprintf "old%d" i)) in
  let transitions = List.init depth (fun i -> Ts.trans t.o_ts olds.(i) steps.(i) olds.(i + 1)) in
  (* The origin is the path's [j]th state, and with [since], some step
     before it triggered and every step since held [between] *)
  let ends_at j =
    let since_trigger =
      match since with
      | None -> []
      | Some (trigger, between) ->
          [
            Z3.Boolean.mk_or ctx
              (List.init j (fun i ->
                   Z3.Boolean.mk_and ctx
                     (trigger olds.(i) steps.(i)
                     :: List.init (j - i - 1) (fun k -> between olds.(i + k + 1) steps.(i + k + 1))
                     )));
          ]
    in
    Z3.Boolean.mk_and ctx (Symbolic.equal t.o origin olds.(j) :: since_trigger)
  in
  let ends = List.init (depth + 1) ends_at in
  let reached =
    Z3.Boolean.mk_and ctx ((Ts.init t.o_ts olds.(0) :: transitions) @ [ Z3.Boolean.mk_or ctx ends ])
  in
  let from assumed =
    Ts.with_init t.n_ts (fun s ->
        Z3.Boolean.mk_and ctx (admitted s @ [ image t ?clauses ~assumed ~tag:"origin" ~origin s ]))
  in
  let read model =
    let rec first j = function
      | [] -> j
      | e :: rest -> if holds model e then j else first (j + 1) rest
    in
    let j = first 0 ends in
    let path =
      Ts.read_path t.o_ts model
        ~states:(List.filteri (fun i _ -> i <= j) (Array.to_list olds))
        ~steps:(List.filteri (fun i _ -> i < j) (Array.to_list steps))
    in
    {
      clause = clause_in t model origin;
      fields = read_old t model origin;
      (* A step no transition handles leaves the state as it is: without
         it, the path still reaches the entity *)
      path =
        {
          path with
          steps =
            List.filter
              (fun (st : Ears.Finding.step) ->
                match st.outcome with
                | Transitioned _ -> true
                | Rejected _ | Ignored _ | Unhandled -> false)
              path.steps;
        };
    }
  in
  { searched = from (fun _ -> [ reached ]); proved = from assumed; origin = read }

let through (old_path : Ears.Finding.counterexample) (c : P.clause)
    (new_path : Ears.Finding.counterexample) : Ears.Finding.counterexample =
  {
    config = old_path.config;
    initial = old_path.initial;
    steps =
      old_path.steps
      @ ({
           event = "migrate";
           params = [];
           outcome = Transitioned c.id;
           commands = [];
           calls = [];
           state = new_path.initial;
         }
          : Ears.Finding.step)
        :: new_path.steps;
  }

let one_step t side ?(assumed = fun _ -> []) ~depth:_ () : Triage.context =
  let sym, ts = match side with `Old -> (t.o, t.o_ts) | `New -> (t.n, t.n_ts) in
  let spec = Symbolic.spec sym in
  let s = Symbolic.fresh_state sym ~tag:"one" in
  let e = Ts.fresh_step ts ~tag:"one" in
  let params event =
    match find_signature event spec.events with Some sg -> sg.sig_params | None -> []
  in
  {
    ts;
    s;
    e;
    background =
      (fun () ->
        let solver = Minimal.solver (context t) in
        Symbolic.add sym solver (valid sym s @ assumed s);
        solver);
    event_fields = (fun _ -> state_field :: List.map fst spec.fields);
    witness =
      (fun solver ~fields ~event ->
        Option.map
          (fun model ->
            List.filter_map
              (fun ((f, ty) as field) ->
                if List.mem f fields && is_shown_in_full ty then
                  Some (f, Symbolic.read_field sym model s ~candidates:[] field)
                else None)
              spec.fields
            @
            if List.mem event (Ts.events ts) then
              List.map
                (fun (p, ty) ->
                  (p, Symbolic.read_value sym model ty (List.assoc p (Ts.params_of e event))))
                (params event)
            else [])
          (Z3.Solver.get_model solver));
  }
