open Ears
open Ast
module S = System_ast
module P = Product
module I = Instances
module R = Replay_trace
module T = Traces.Trace

type summary = { states : int; steps : int; members : int }

(* --- One instance per member the trace records --- *)

(* The product's instances: each population's first instance is a
   placeholder no member is, so that every member, whoever its parent, is
   an instance of its own with its parent's instance as parent *)
type expansion = {
  product : P.t;
  rules : Check.rule list list;  (** the system rules over the instances, by choice of instances *)
  instance_of : ((string * T.value) * string) list;  (** (population, key) -> instance *)
}

let placeholder_key = T.VString "#none"

(* The members a trace names, by population in order of appearance: in a
   state, with the key of its parent; as the key a rule addresses; as the
   member an own event is for *)
let named_members (checked : Check.checked) (trace : R.t) =
  let seen = Hashtbl.create 16 in
  let order = ref [] in
  let note pop key parent =
    match Hashtbl.find_opt seen (pop, key) with
    | Some (Some _) -> ()
    | Some None when Option.is_none parent -> ()
    | Some None | None ->
        if not (Hashtbl.mem seen (pop, key)) then order := (pop, key) :: !order;
        Hashtbl.replace seen (pop, key) parent
  in
  let in_state (st : R.state) =
    List.iter
      (fun (pop, ms) ->
        let via = Option.map snd (P.parent checked.product (P.component checked.product pop)) in
        List.iter
          (fun (key, fields) -> note pop key (Option.bind via (fun v -> List.assoc_opt v fields)))
          ms)
      st.members
  in
  let in_event = function
    | R.System { name; params; _ } ->
        List.iter
          (fun (r : Check.rule) ->
            if r.source.event = name then
              List.iter
                (fun (pop, k) ->
                  match k with
                  | Var p -> (
                      match List.assoc_opt p params with
                      | Some key -> note pop key None
                      | None -> ())
                  | _ -> ())
                r.addressing)
          checked.rules
    | R.Own { comp; key = Some key; _ } -> note comp key None
    | R.Own { key = None; _ } -> ()
  in
  in_state trace.initial;
  List.iter
    (fun (ev, st) ->
      in_event ev;
      in_state st)
    trace.steps;
  List.rev_map (fun (pop, key) -> (pop, key, Hashtbl.find seen (pop, key))) !order

let depth product pop = List.length (P.lineage product pop)

let expand (checked : Check.checked) trace =
  let product = checked.product in
  let members =
    List.stable_sort
      (fun (a, _, _) (b, _, _) -> compare (depth product a) (depth product b))
      (named_members checked trace)
  in
  let instance_of, extras, _ =
    List.fold_left
      (fun (instance_of, extras, counts) (pop, key, parent_key) ->
        let index = 1 + Option.value (List.assoc_opt pop counts) ~default:1 in
        let parent =
          match (P.parent product (P.component product pop), parent_key) with
          | Some (p, _), Some pk -> List.assoc_opt (P.name p, pk) instance_of
          | Some _, None | None, _ -> None
        in
        ( instance_of @ [ ((pop, key), P.instance_name pop index) ],
          extras @ [ { P.of_pop = pop; index; parent } ],
          (pop, index) :: List.remove_assoc pop counts ))
      ([], [], []) members
  in
  let expanded = P.with_instances product extras in
  { product = expanded; rules = I.groups expanded checked.rules; instance_of }

let key_of exp inst =
  List.find_map (fun (pk, i) -> if i = inst then Some (snd pk) else None) exp.instance_of

(* --- A recorded state over the product's names --- *)

let members_of (st : R.state) pop = Option.value (List.assoc_opt pop st.members) ~default:[]

let record exp (st : R.state) (c : P.component) =
  if not (P.is_population c) then Option.value (List.assoc_opt (P.name c) st.singletons) ~default:[]
  else
    match key_of exp (P.name c) with
    | Some key -> Option.value (List.assoc_opt key (members_of st (P.origin c))) ~default:[]
    | None -> []

let present exp (st : R.state) (c : P.component) =
  match key_of exp (P.name c) with
  | Some key -> List.mem_assoc key (members_of st (P.origin c))
  | None -> false

let env exp (trace : R.t) (st : R.state) =
  (state_field, T.VState "Running")
  :: List.concat_map
       (fun (c : P.component) ->
         let ghosts =
           if P.is_population c then
             [
               (P.present (P.name c), T.VBool (present exp st c));
               (P.key (P.name c), Option.value (key_of exp (P.name c)) ~default:placeholder_key);
             ]
           else []
         in
         (* a member not created yet is in its initial state, which its
            creation's step reads *)
         let fields =
           if P.is_population c && not (present exp st c) then
             [ (state_field, T.VEnum c.spec.initial.init_state) ]
           else record exp st c
         in
         ghosts @ List.map (fun (f, v) -> (P.field (P.name c) f, v)) fields)
       exp.product.components
  @ List.concat_map
      (fun (comp, values) -> List.map (fun (f, v) -> (P.field comp f, v)) values)
      trace.config

(* --- Findings --- *)

type files = { system_file : string; trace_file : string }

let in_trace files ?trace kind ids message : Report.located =
  { file = files.trace_file; finding = Finding.make ?trace Finding.Error kind ids message }

let in_system files ~line ~trace kind ids message : Report.located =
  { file = files.system_file; finding = Finding.make ~line ~trace Finding.Error kind ids message }

let member_name exp inst =
  match key_of exp inst with
  | Some key ->
      Printf.sprintf "%s[%s]" (P.origin (P.component exp.product inst)) (T.string_of_value key)
  | None -> inst

let eval_error files ~trace ids (e : T.eval_error) =
  let kind =
    match e with
    | IntOverflow _ -> Finding.TraceIntOverflow
    | MissingKey _ -> Finding.TraceMissingKey
    | MissingCall _ -> Finding.TraceMissingCall
  in
  in_trace files ~trace kind ids (T.string_of_eval_error e)

(* Product expressions call the members' predicates, which elaboration
   inlines *)
let elaborated exp e = Elaborate.expr exp.product.base e
let holds exp ~env e = Traces.Trace_eval.eval_bool ~states:[] ~env (elaborated exp e)

(* --- What each state must satisfy --- *)

let real_instances exp pop =
  List.filter (fun i -> Option.is_some (key_of exp i)) (I.instances exp.product pop)

(* A present member's parent exists and its link names it *)
let parent_links files exp (st : R.state) at =
  List.filter_map
    (fun (c : P.component) ->
      match P.parent exp.product c with
      | Some (p, via) when present exp st c ->
          let link = List.assoc_opt via (record exp st c) in
          if present exp st p && Option.equal T.equal_value link (key_of exp (P.name p)) then None
          else
            Some
              (in_system files ~line:c.decl.comp_line ~trace:(Finding.At_state at)
                 Finding.TraceInvariantViolation
                 [ P.origin c ^ "." ^ via ]
                 (Printf.sprintf "%s's %s does not name an existing member of %s"
                    (member_name exp (P.name c))
                    via (P.origin p)))
      | Some _ | None -> None)
    exp.product.components

let present_members exp st pop =
  List.filter (fun inst -> present exp st (P.component exp.product inst)) (real_instances exp pop)

(* The members an invariant of one or two members is about, as the
   renaming that reads it of them *)
let readings exp (st : R.state) (i : Check.invariant) ~two =
  let here = present_members exp st i.pop in
  if not two then List.map (fun a -> ([ a ], I.chain exp.product a)) here
  else
    List.concat_map
      (fun a ->
        List.filter_map
          (fun b ->
            if a = b then None
            else
              let second =
                List.map (fun (pop, inst) -> (P.copy_name pop, inst)) (I.chain exp.product b)
              in
              Some ([ a; b ], second @ I.chain exp.product a))
          here)
      here

let broken files (i : Check.invariant) at what =
  in_system files ~line:i.inv.inv_line ~trace:(Finding.At_state at) Finding.TraceInvariantViolation
    [ i.inv.inv_id ]
    (Printf.sprintf "state #%d breaks %s%s" at i.inv.inv_id what)

let of_members files exp env st at (i : Check.invariant) ~two =
  List.filter_map
    (fun (who, renaming) ->
      match holds exp ~env (I.rename ~per:[] renaming i.holds) with
      | Ok true -> None
      | Ok false ->
          Some
            (broken files i at (" for " ^ String.concat " and " (List.map (member_name exp) who)))
      | Error e -> Some (eval_error files ~trace:(Finding.At_state at) [ i.inv.inv_id ] e))
    (readings exp st i ~two)

(* A cap counts the members satisfying its condition, all together or
   per parent *)
let of_cap files exp env st at (i : Check.invariant) ~bound ~per_parent =
  let parent_of inst =
    if per_parent then
      match P.parent exp.product (P.component exp.product inst) with
      | Some (p, _) -> Some (P.name p)
      | None -> None
    else None
  in
  let counted, errors =
    List.partition_map
      (fun inst ->
        match holds exp ~env (I.rename ~per:[] (I.chain exp.product inst) i.holds) with
        | Ok b -> Left (inst, b)
        | Error e -> Right (eval_error files ~trace:(Finding.At_state at) [ i.inv.inv_id ] e))
      (present_members exp st i.pop)
  in
  let satisfying = List.filter_map (fun (inst, b) -> if b then Some inst else None) counted in
  let groups = List.sort_uniq compare (List.map parent_of satisfying) in
  let over =
    List.filter_map
      (fun g ->
        let members = List.filter (fun inst -> parent_of inst = g) satisfying in
        if List.length members > bound then
          Some
            (broken files i at
               (Printf.sprintf ": %d members of %s%s satisfy its condition, at most %d may (%s)"
                  (List.length members)
                  (P.origin (P.component exp.product i.pop))
                  (match g with Some p -> " on " ^ member_name exp p | None -> "")
                  bound
                  (String.concat ", " (List.map (member_name exp) members))))
        else None)
      groups
  in
  errors @ over

(* An accumulator's value: the sum over the recorded members, every one or
   the children of [head] *)
let accumulated exp env st ~head (acc : Check.accumulator) =
  let parent_of inst =
    Option.map (fun (p, _) -> P.name p) (P.parent exp.product (P.component exp.product inst))
  in
  List.fold_left
    (fun total inst ->
      match total with
      | Error _ -> total
      | Ok n -> (
          let at = I.rename ~per:[] (I.chain exp.product inst) in
          if acc.per_parent && parent_of inst <> head then total
          else
            match holds exp ~env (at acc.condition) with
            | Error e -> Error e
            | Ok false -> total
            | Ok true -> (
                match
                  Traces.Trace_eval.eval_expr ~states:[] ~env (elaborated exp (at acc.value))
                with
                | Ok (T.VInt v) -> Ok (n + v)
                | Ok (T.VBool _ | T.VString _ | T.VState _ | T.VEnum _ | T.VSet _ | T.VMap _) ->
                    total
                | Error e -> Error e)))
    (Ok 0)
    (present_members exp st acc.counted)

(* An invariant comparing aggregates, each counted over the recorded
   members, for the member it is about or for the whole system *)
let of_aggregate files exp env st at (i : Check.invariant) accumulators =
  let check ~head renaming who =
    let values =
      List.fold_left
        (fun acc (a : Check.accumulator) ->
          Result.bind acc (fun vs ->
              Result.map (fun n -> (a.acc, T.VInt n) :: vs) (accumulated exp env st ~head a)))
        (Ok []) accumulators
    in
    match
      Result.bind values (fun values ->
          Result.map
            (fun ok -> (ok, values))
            (holds exp ~env:(values @ env) (I.rename ~per:[] renaming i.holds)))
    with
    | Ok (true, _) -> None
    | Ok (false, values) ->
        let shown =
          List.map2
            (fun a (_, v) ->
              Printf.sprintf "%s = %s" (S.string_of_expr (S.aggregate a)) (T.string_of_value v))
            (S.aggregates i.inv.predicate) (List.rev values)
        in
        Some (broken files i at (Printf.sprintf "%s (%s)" who (String.concat ", " shown)))
    | Error e -> Some (eval_error files ~trace:(Finding.At_state at) [ i.inv.inv_id ] e)
  in
  match i.inv.head with
  | Whole -> Option.to_list (check ~head:None [] "")
  | Members _ ->
      List.filter_map
        (fun q -> check ~head:(Some q) (I.chain exp.product q) (" for " ^ member_name exp q))
        (present_members exp st i.pop)

let invariants files exp (checked : Check.checked) env (st : R.state) at =
  List.concat_map
    (fun (i : Check.invariant) ->
      match i.shape with
      | One -> of_members files exp env st at i ~two:false
      | Two -> of_members files exp env st at i ~two:true
      | Cap { bound; per_parent } -> of_cap files exp env st at i ~bound ~per_parent
      | Aggregate accumulators -> of_aggregate files exp env st at i accumulators)
    checked.invariants

let check_state files exp checked trace st at =
  match parent_links files exp st at with
  | [] -> invariants files exp checked (env exp trace st) st at
  | broken -> broken

(* The first state: every singleton in a valid initial state, no member yet *)
let check_initial files exp (trace : R.t) =
  let env = env exp trace trace.initial in
  let trace_pos = Finding.At_state 0 in
  List.concat_map
    (fun (c : P.component) ->
      if P.is_population c then
        if present exp trace.initial c then
          [
            in_trace files ~trace:trace_pos Finding.TraceNotInitial []
              (Printf.sprintf "%s exists in the first state: members are created by system rules"
                 (member_name exp (P.name c)));
          ]
        else []
      else
        List.filter_map
          (fun (what, e) ->
            match holds exp ~env e with
            | Ok true -> None
            | Ok false ->
                Some
                  (in_trace files ~trace:trace_pos Finding.TraceNotInitial []
                     (Printf.sprintf "%s does not start in a valid initial state: %s" (P.name c)
                        what))
            | Error err -> Some (eval_error files ~trace:trace_pos [] err))
          (("its initial state " ^ c.spec.initial.init_state, P.in_state c c.spec.initial.init_state)
          :: List.map (fun (id, e) -> (id, P.rename c ~env:[] e)) (initial_conditions c.spec)))
    exp.product.components

(* --- Steps --- *)

(* What the spec does with an event in a state: the rule that fires, and
   the updates of its targets' steps; [None] when no rule fires, or the
   rule selected is refused, which leaves the state as it is *)
type fired = { rule : Check.rule; labels : string list; updates : (string * expr) list }

let ( let* ) = Result.bind

let rec all_hold exp ~env = function
  | [] -> Ok true
  | e :: es -> (
      match holds exp ~env e with Ok true -> all_hold exp ~env es | (Ok false | Error _) as r -> r)

let rec first_choice exp ~env = function
  | [] -> Ok None
  | (ch : Generic.choice) :: rest ->
      let* yes = all_hold exp ~env ch.condition in
      if yes then Ok (Some ch) else first_choice exp ~env rest

(* Each target takes the first of its steps that holds; the rule is
   refused when one has none *)
let take_targets exp ~env (r : Check.rule) =
  List.fold_left
    (fun acc t ->
      let* acc = acc in
      match acc with
      | None -> Ok None
      | Some (labels, updates) -> (
          let* ch = first_choice exp ~env (Generic.choices exp.product t) in
          match ch with
          | Some ch -> Ok (Some (labels @ Option.to_list ch.label, updates @ ch.updates))
          | None -> Ok None))
    (Ok (Some ([], [])))
    r.targets

(* The rules of one choice of instances, as the product orders them: a
   rule is selected by the first selection (without its [all] conditions)
   that holds, and fires when its acceptance and every target accept *)
let fire_group exp ~env event (group : Check.rule list) =
  let conj = List.fold_left (fun acc e -> BinOp (And, acc, e)) (BoolLit true) in
  let rec go earlier = function
    | [] -> Ok None
    | (r : Check.rule) :: rest -> (
        let earlier' = if r.selectable then earlier @ [ r.selection ] else earlier in
        if r.source.event <> event || not (S.changes_state r.source) then go earlier' rest
        else
          let guard =
            List.map (fun (inst, k) -> BinOp (Eq, Var (P.key inst), k)) r.addressing
            @ r.selection
            @ List.map (fun sel -> Not (conj sel)) earlier
            @ List.map snd r.acceptance
          in
          let* selected = all_hold exp ~env guard in
          if not selected then go earlier' rest
          else
            let* taken = take_targets exp ~env r in
            match taken with
            | Some (labels, updates) -> Ok (Some { rule = r; labels; updates })
            | None -> go earlier' rest)
  in
  go [] group

let fire_system exp ~env event =
  List.fold_left
    (fun acc group ->
      let* acc = acc in
      match acc with Some _ -> Ok acc | None -> fire_group exp ~env event group)
    (Ok None) exp.rules

(* A member's own event: its first rule that accepts it *)
let fire_own exp ~env inst event params =
  let target = Check.Stepped { comp = inst; event; args = List.map (fun (p, _) -> Var p) params } in
  let* ch = first_choice exp ~env (Generic.choices exp.product target) in
  Ok (Option.map (fun (ch : Generic.choice) -> (ch.label, ch.updates)) ch)

let apply exp ~env updates =
  let* values =
    Traces.Trace_itf.map_results_s
      (fun (f, e) ->
        Result.map
          (fun v -> (f, v))
          (Traces.Trace_eval.eval_expr ~states:[] ~env (elaborated exp e)))
      updates
  in
  Ok (values @ List.filter (fun (f, _) -> not (List.mem_assoc f values)) env)

(* The event's params over the product: an instance's value of a
   per-member param is a param of its own *)
let system_params exp params per =
  params
  @ List.concat_map
      (fun (p, pop, values) ->
        List.filter_map
          (fun (key, v) ->
            Option.map
              (fun inst -> (P.instance_param ~pop ~inst p, v))
              (List.assoc_opt (pop, key) exp.instance_of))
          values)
      per

(* A per-member param with no value for a member of its population: the
   system refuses the event as invalid, as the generated [step] does *)
let missing_value (st : R.state) per =
  List.exists
    (fun (_, pop, values) ->
      List.exists
        (fun (key, _) -> not (List.exists (fun (k, _) -> T.equal_value k key) values))
        (members_of st pop))
    per

(* --- What a step must do --- *)

type difference =
  | Exists of { inst : string; expected : bool }
  | Field of { inst : string; field : string; expected : T.value option; recorded : T.value }

(* A member the step creates may hold a field its creation leaves to its
   initial condition, which the spec does not choose: it is taken as
   recorded *)
let differences exp ~model ~(before : R.state) (st : R.state) =
  List.concat_map
    (fun (c : P.component) ->
      let name = P.name c in
      let created = P.is_population c && not (present exp before c) in
      let fields () =
        List.filter_map
          (fun (f, v) ->
            match List.assoc_opt (P.field name f) model with
            | Some e when T.equal_value e v -> None
            | None when created -> None
            | expected -> Some (Field { inst = name; field = f; expected; recorded = v }))
          (record exp st c)
      in
      if not (P.is_population c) then fields ()
      else if Option.is_none (key_of exp name) then []
      else
        let expected = List.assoc_opt (P.present name) model = Some (T.VBool true) in
        match (expected, present exp st c) with
        | true, true -> fields ()
        | false, false -> []
        | expected, (true | false) -> [ Exists { inst = name; expected } ])
    exp.product.components

let describe exp = function
  | Exists { inst; expected = true } ->
      Printf.sprintf "%s does not exist, where the spec has it" (member_name exp inst)
  | Exists { inst; expected = false } ->
      Printf.sprintf "%s exists, where the spec has no such member" (member_name exp inst)
  | Field { inst; field; expected; recorded } ->
      Printf.sprintf "%s.%s is %s, where the spec gives %s" (member_name exp inst) field
        (T.string_of_value recorded)
        (match expected with Some v -> T.string_of_value v | None -> "no value")

let inst_of = function Exists { inst; _ } | Field { inst; _ } -> inst

(* The members a [step every] of the rule steps that the recorded state
   leaves as they were *)
let torn exp (f : fired) ~before ~after diffs =
  List.filter
    (fun inst ->
      let c = P.component exp.product inst in
      List.exists (fun d -> inst_of d = inst) diffs
      && present exp before c && present exp after c
      && record exp before c = record exp after c)
    (List.sort_uniq compare
       (List.filter_map
          (function
            | Check.Stepped_every { comp; _ } -> Some comp
            | Check.Stepped _ | Check.Created _ -> None)
          f.rule.targets))

let event_name = function
  | R.System { name; _ } -> name
  | R.Own { comp; name; _ } -> comp ^ "." ^ name

let mismatch files exp ~trace ev fired diffs =
  let what =
    match fired with
    | Some (id, labels) ->
        Printf.sprintf "%s fires %s%s" (event_name ev) id
          (if labels = [] then "" else " (" ^ String.concat ", " labels ^ ")")
    | None -> Printf.sprintf "no rule changes the state on %s" (event_name ev)
  in
  in_trace files ~trace Finding.TraceIllegalTransition
    (match fired with Some (id, _) -> [ id ] | None -> [])
    (Printf.sprintf "%s, but %s" what (String.concat "; " (List.map (describe exp) diffs)))

let check_step files exp (trace : R.t) ~at before (ev, after) =
  let trace_pos = Finding.At_step { from_state = at - 1; to_state = at } in
  let env = env exp trace before in
  let outcome =
    match ev with
    | R.System { per; _ } when missing_value before per -> Ok (None, env)
    | R.System { name; params; per } ->
        let env = system_params exp params per @ env in
        let* fired = fire_system exp ~env name in
        let* model = match fired with Some f -> apply exp ~env f.updates | None -> Ok env in
        Ok (Option.map (fun f -> `System f) fired, model)
    | R.Own { comp; key; name; params } ->
        let inst =
          match key with None -> Some comp | Some k -> List.assoc_opt (comp, k) exp.instance_of
        in
        let env = params @ env in
        let* fired =
          match inst with Some inst -> fire_own exp ~env inst name params | None -> Ok None
        in
        let* model = match fired with Some (_, u) -> apply exp ~env u | None -> Ok env in
        Ok (Option.map (fun (label, _) -> `Own label) fired, model)
  in
  match outcome with
  | Error e -> [ eval_error files ~trace:trace_pos [] e ]
  | Ok (fired, model) -> (
      match differences exp ~model ~before after with
      | [] -> []
      | diffs -> (
          match fired with
          | Some (`System f) -> (
              match torn exp f ~before ~after diffs with
              | [] ->
                  [
                    mismatch files exp ~trace:trace_pos ev (Some (f.rule.source.id, f.labels)) diffs;
                  ]
              | missed ->
                  [
                    in_system files ~line:f.rule.source.line ~trace:trace_pos
                      Finding.TraceTornBroadcast [ f.rule.source.id ]
                      (Printf.sprintf
                         "%s fires %s, whose step every reaches %s, and state #%d leaves %s as \
                          before: %s"
                         (event_name ev) f.rule.source.id
                         (String.concat ", " (List.map (member_name exp) missed))
                         at
                         (if List.length missed = 1 then "it" else "them")
                         (String.concat "; "
                            (List.map (describe exp)
                               (List.filter (fun d -> List.mem (inst_of d) missed) diffs))));
                  ])
          | Some (`Own label) ->
              [ mismatch files exp ~trace:trace_pos ev (Option.map (fun l -> (l, [])) label) diffs ]
          | None -> [ mismatch files exp ~trace:trace_pos ev None diffs ]))

(* --- The trace --- *)

let verify ~system_file ~trace_file (checked : Check.checked) text =
  let files = { system_file; trace_file } in
  match R.parse checked.product text with
  | Error { at; message } ->
      Error
        [
          in_trace files
            ~trace:(match at with Some i -> Finding.At_state i | None -> Finding.Whole_trace)
            Finding.InvalidTrace [] message;
        ]
  | Ok trace -> (
      let exp = expand checked trace in
      let first =
        check_initial files exp trace @ check_state files exp checked trace trace.initial 0
      in
      let _, _, later =
        List.fold_left
          (fun (at, before, acc) (ev, after) ->
            let at = at + 1 in
            (* a step from a state whose parent links are broken reads
               members that are not there *)
            let step =
              if parent_links files exp before (at - 1) = [] then
                check_step files exp trace ~at before (ev, after)
              else []
            in
            (at, after, acc @ step @ check_state files exp checked trace after at))
          (0, trace.initial, []) trace.steps
      in
      match first @ later with
      | [] ->
          Ok
            {
              states = 1 + List.length trace.steps;
              steps = List.length trace.steps;
              members = List.length exp.instance_of;
            }
      | findings -> Error findings)
