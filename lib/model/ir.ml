open Ears.Ast

type command_spec = { cmd_spec_name : string; cmd_spec_fields : (string * ty) list }

(* An EventDriven rule with its event's declared params *)
type event_rule = {
  rule_id : string;
  event : string;
  params : (string * ty) list;
  guard : expr option;
  outcome : outcome;
}

type invariant = { inv_rule_id : string; inv_state : string option; inv_predicate : expr }
type forbid_emit = { forbid_rule_id : string; forbid_state : string; forbid_commands : string list }

(* A sub-machine type, as the importing spec sees it: a value of the type is
   the sub-machine's status, since a spec can only read a child's status
   ([->status]) and set it ([set_status]). *)
type sub_machine = {
  sub_alias : string;  (** the import alias, which names the type *)
  sub_states : string list;  (** the imported spec's states *)
}

(* Which spec, at which version, a core was generated from: persisted
   records carry it ({!Ears.Spec_hash}) *)
type identity = { version : int; hash : string }

type model = {
  sub_machines : sub_machine list;
  enums : enum_decl list;
  types : type_decl list;
  configs : config_decl list;
  fns : fn_decl list;
      (** the configuration values, with their [where] elaborated: a generated core receives them
          from the shell *)
  domain : string;
  entity_name : string;
  state_field : string;
  states : string list;
  payloads : (string * (string * ty) list) list;
      (** the fields each state declares in its payload (only states that declare some), as in
          {!Ears.Ast.spec}; [fields] lists them too *)
  initial : initial;
  identity : identity;
  fields : (string * ty) list;
  commands : command_spec list;
  event_rules : event_rule list;
  invariants : invariant list;
  forbid_emits : forbid_emit list;
}

(* The State-typed field, which holds the status *)
let find_state_field_name fields =
  let is_state = function
    | TState _ -> true
    | TInt | TBool | TString | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _ -> false
  in
  match List.find_opt (fun (_, ty) -> is_state ty) fields with
  | Some (name, _) -> name
  | None -> "status"

let dedup xs =
  let seen = Hashtbl.create 16 in
  List.filter
    (fun x ->
      if Hashtbl.mem seen x then false
      else (
        Hashtbl.add seen x ();
        true))
    xs

(* Declared params of [event]; the type checker guarantees the declaration
   exists and that every rule for the event lists exactly these names. *)
let event_params (spec : spec) event =
  match find_signature event spec.events with
  | Some s -> s.sig_params
  | None -> invalid_arg ("Ir.event_params: undeclared event " ^ event)

(* Declared payload fields of an emitted command; the type checker
   guarantees the declaration exists with matching arity. *)
let command_fields (model : model) name =
  match List.find_opt (fun cs -> cs.cmd_spec_name = name) model.commands with
  | Some cs -> cs.cmd_spec_fields
  | None -> invalid_arg ("Ir.command_fields: undeclared command " ^ name)

(* Event rules grouped by event, in first-occurrence order of events and
   rule order within each event: the order generated [step]s try them in *)
let rules_by_event (rules : event_rule list) : (string * event_rule list) list =
  dedup (List.map (fun r -> r.event) rules)
  |> List.map (fun e -> (e, List.filter (fun r -> r.event = e) rules))

(* The states of the sub-machine imported as [alias]; [of_spec] includes
   every sub-machine type the spec uses. *)
let sub_machine_states (model : model) alias =
  match List.find_opt (fun s -> s.sub_alias = alias) model.sub_machines with
  | Some s -> s.sub_states
  | None -> invalid_arg ("Ir.sub_machine_states: unknown sub-machine " ^ alias)

(* The import aliases a type refers to as sub-machine types *)
let rec sub_machine_refs = function
  | TRef alias -> [ alias ]
  | TSet t -> sub_machine_refs t
  | TMap (k, v) -> sub_machine_refs k @ sub_machine_refs v
  | TInt | TBool | TString | TState _ | TEnum _ | TNamed _ -> []

(* [imported_specs] maps import aliases to the imported specs. Every
   sub-machine type the spec uses must have its imported spec there: code
   generators declare its status type. *)
let of_spec ?(imported_specs : (string * spec) list = []) (spec : spec) : model =
  let identity =
    {
      version = spec.version;
      hash =
        Ears.Spec_hash.hash
          ~imported_states:(List.map (fun (alias, (s : spec)) -> (alias, s.states)) imported_specs)
          spec;
    }
  in
  let spec = Ears.Elaborate.spec spec in
  let used_types =
    List.map snd spec.fields
    @ List.concat_map (fun s -> List.map snd s.sig_params) (spec.events @ spec.commands)
  in
  List.iter
    (fun alias ->
      if not (List.mem_assoc alias imported_specs) then
        invalid_arg
          (Printf.sprintf "Ir.of_spec: sub-machine type %s used without its imported spec" alias))
    (List.concat_map sub_machine_refs used_types);
  let event_rules =
    List.filter_map
      (fun rule ->
        match rule.kind with
        | EventDriven { event; guard; outcome; _ } ->
            Some { rule_id = rule.id; event; params = event_params spec event; guard; outcome }
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
      spec.rules
  in
  let commands =
    List.map (fun s -> { cmd_spec_name = s.sig_name; cmd_spec_fields = s.sig_params }) spec.commands
  in
  let invariants =
    List.filter_map
      (fun rule ->
        match rule.kind with
        | Ubiquitous { predicate; _ } ->
            Some { inv_rule_id = rule.id; inv_state = None; inv_predicate = predicate }
        | StateDriven { state; predicate; _ } ->
            Some { inv_rule_id = rule.id; inv_state = Some state; inv_predicate = predicate }
        | StateForbidEmit _ | Temporal _ | EventDriven _ -> None)
      spec.rules
  in
  let forbid_emits =
    List.filter_map
      (fun rule ->
        match rule.kind with
        | StateForbidEmit { state; commands; _ } ->
            Some { forbid_rule_id = rule.id; forbid_state = state; forbid_commands = commands }
        | Ubiquitous _ | StateDriven _ | Temporal _ | EventDriven _ -> None)
      spec.rules
  in
  {
    sub_machines =
      List.filter_map
        (fun (imp : import_decl) ->
          List.assoc_opt imp.import_alias imported_specs
          |> Option.map (fun (s : spec) -> { sub_alias = imp.import_alias; sub_states = s.states }))
        spec.imports;
    enums = spec.enums;
    types = spec.types;
    configs = spec.configs;
    fns = spec.fns;
    domain = spec.domain;
    entity_name = spec.entity_name;
    state_field;
    states = spec.states;
    payloads = spec.payloads;
    initial = spec.initial;
    identity;
    fields = spec.fields;
    commands;
    event_rules;
    invariants;
    forbid_emits;
  }

(* --- State payloads (state-scoped fields) --- *)

let has_payloads (model : model) = model.payloads <> []

let payload_of (model : model) state =
  match List.assoc_opt state model.payloads with Some fs -> fs | None -> []

let is_payload_field (model : model) name =
  List.exists (fun (_, fs) -> List.mem_assoc name fs) model.payloads

(* The fields every state holds, but the status *)
let entity_fields (model : model) =
  List.filter (fun (f, _) -> f <> model.state_field && not (is_payload_field model f)) model.fields

(* The fields a state holds, but the status: the entity's, then its
   payload's, in [fields] order *)
let fields_in (model : model) state =
  List.filter
    (fun (f, _) ->
      f <> model.state_field
      && ((not (is_payload_field model f)) || List.mem_assoc f (payload_of model state)))
    model.fields

(* The states the rule's guard admits, and the single pinned state if any *)
let admitted_states (model : model) (r : event_rule) =
  Ears.Ast.guard_states_in ~states:model.states r.guard

let pinned_state (model : model) (r : event_rule) =
  match Option.bind r.guard (Ears.Ast.pinned_state_in ~states:model.states) with
  | Some s -> Some s
  | None -> ( match admitted_states model r with [ s ] -> Some s | _ -> None)

(* How a transition makes the next state. [Keep_variant]: the status
   does not change (a [stay], or a move to the state the guard pins), so
   the payload is kept, with the updates applied. [Enter target]: the
   rule enters another state, whose fields get [values]: the update, or
   the current value ([None]) of a field every state holds or that the
   pinned source state's payload carries over. *)
type next_state =
  | Keep_variant
  | Enter of { target : string; values : (string * expr option) list }

let next_state (model : model) (r : event_rule) ~target ~updates =
  match target with
  | Stay -> Keep_variant
  | Goto t when (not (has_payloads model)) || pinned_state model r = Some t -> Keep_variant
  | Goto t ->
      Enter
        {
          target = t;
          values = List.map (fun (f, _) -> (f, List.assoc_opt f updates)) (fields_in model t);
        }

(* The payload fields an expression reads *)
let payload_reads (model : model) e = List.filter (is_payload_field model) (Ears.Ast.expr_vars [] e)

(* The rule reads a payload field (in its guard, updates or command
   arguments, or by carrying it into the state it enters), or updates
   one of the payload it keeps: the generated code must first narrow the
   state to the pinned one *)
let touches_payload (model : model) (r : event_rule) =
  has_payloads model
  &&
  match r.outcome with
  | Reject _ | Ignore _ -> List.concat_map (payload_reads model) (Option.to_list r.guard) <> []
  | Transition { target; updates; commands } -> (
      List.concat_map (payload_reads model)
        (Option.to_list r.guard @ List.map snd updates
        @ List.concat_map (fun c -> c.cmd_args) commands)
      <> []
      ||
      match next_state model r ~target ~updates with
      | Keep_variant -> List.exists (fun (f, _) -> is_payload_field model f) updates
      | Enter { values; _ } ->
          List.exists (fun (f, v) -> v = None && is_payload_field model f) values)

(* The guard tests the pinned state before anything else: its leftmost
   conjunct is [status == S] *)
let rec pins_first (model : model) (e : expr) =
  match e with
  | BinOp (And, l, _) -> pins_first model l
  | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte | Or | Implies | Add | Sub | Mul | Div | Mod), _, _)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      Option.is_some (Ears.Ast.pinned_state_in ~states:model.states e)

(* The states admitted by the rule's guard when the rule uses a payload *)
let payload_states (model : model) (r : event_rule) =
  if not (touches_payload model r) then []
  else
    match pinned_state model r with
    | Some s -> [ s ]
    | None ->
        let sts = admitted_states model r in
        if sts <> [] && List.length sts < List.length model.states then sts else []

(* The pinned state, when the rule uses its payload *)
let payload_state (model : model) (r : event_rule) =
  match payload_states model r with [ s ] -> Some s | _ -> None

(* The states the generated code must narrow to before it evaluates the
   rule's guard: the admitted states, when the rule uses a payload and the
   guard does not test the single pinned state first *)
let narrowing_states (model : model) (r : event_rule) =
  match (payload_states model r, r.guard) with
  | [ s ], Some g when not (pins_first model g) -> [ s ]
  | [ _ ], _ -> []
  | sts, _ -> sts

let narrowing (model : model) (r : event_rule) =
  match narrowing_states model r with [ s ] -> Some s | _ -> None

(* The fields a new entity is created with: all but the state field and
   the Set and partial Map fields, which start empty, and the payload
   fields of other states than the initial one *)
let initial_inputs (model : model) =
  let exists f =
    (not (is_payload_field model f)) || List.mem_assoc f (payload_of model model.initial.init_state)
  in
  List.filter
    (fun (f, ty) -> f <> model.state_field && (not (starts_empty ty)) && exists f)
    model.fields

(* The values of an enum the model declares *)
let enum_values (model : model) name =
  match List.find_opt (fun e -> e.enum_name = name) model.enums with
  | Some e -> e.enum_values
  | None -> invalid_arg ("Ir.enum_values: undeclared enum " ^ name)

(* What an initial state satisfies, with the ID each violation is reported
   under: the initial predicate, then the invariants of the initial state *)
let initial_conditions (model : model) (initial : initial) =
  let invariants =
    List.filter_map
      (fun inv ->
        match inv.inv_state with
        | Some s when s <> initial.init_state -> None
        | Some _ | None -> Some (inv.inv_rule_id, inv.inv_predicate))
      model.invariants
  in
  (match initial.init_where with Some predicate -> [ (initial_id, predicate) ] | None -> [])
  @ invariants

(* --- Pure functions --- *)

let has_fns (model : model) = model.fns <> []
let find_fn (model : model) name = List.find_opt (fun f -> f.fn_name = name) model.fns

(* Some of the expressions calls a pure function *)
let calls_fns (model : model) exprs =
  List.exists
    (fun e -> Ears.Ast.fn_calls_in ~is_fn:(fun n -> Option.is_some (find_fn model n)) [] e <> [])
    exprs

let invariants_call_fns (model : model) =
  calls_fns model (List.map (fun i -> i.inv_predicate) model.invariants)

let rules_call_fns (model : model) =
  calls_fns model
    (List.concat_map
       (fun r ->
         Option.to_list r.guard
         @
         match r.outcome with
         | Transition { updates; commands; _ } ->
             List.map snd updates @ List.concat_map (fun c -> c.cmd_args) commands
         | Reject _ | Ignore _ -> [])
       model.event_rules)

(* The values a sample of a pure function's argument of type [ty] ranges
   over: for an Int, small values and the neighbours of every literal its
   contract compares with; every value of a Bool or an enum *)
let sample_values (model : model) (f : fn_decl) ty : expr list =
  let literals acc e = List.rev_append (int_literals e) acc in
  let enum_values e =
    match List.find_opt (fun (d : enum_decl) -> d.enum_name = e) model.enums with
    | Some d -> List.map (fun v -> EnumLit (e, v)) d.enum_values
    | None -> []
  in
  match erase ty with
  | TInt ->
      let near =
        List.concat_map
          (fun n -> [ n - 1; n; n + 1 ])
          (List.fold_left literals [] (f.fn_requires @ f.fn_ensures))
      in
      List.map (fun n -> IntLit n) (List.sort_uniq compare ([ -1; 0; 1; 2; 10; 100 ] @ near))
  | TBool -> [ BoolLit false; BoolLit true ]
  | TEnum e | TRef e -> enum_values e
  | TString | TState _ | TSet _ | TMap _ | TNamed _ -> []

(* At most this many samples of a function's arguments *)
let max_samples = 1000

(* Samples of a pure function's arguments, in its params' order: the
   product of their {!sample_values}, the first [max_samples] of it *)
let samples (model : model) (f : fn_decl) =
  let product =
    List.fold_right
      (fun (_, ty) rest ->
        List.concat_map (fun v -> List.map (fun r -> v :: r) rest) (sample_values model f ty))
      f.fn_params [ [] ]
  in
  List.filteri (fun i _ -> i < max_samples) product

(* --- Configuration values --- *)

let has_configs (model : model) = model.configs <> []
let is_config (model : model) name = List.exists (fun c -> c.config_name = name) model.configs

(* Some of the expressions reads a configuration value *)
let reads_configs (model : model) exprs =
  List.exists (fun e -> List.exists (is_config model) (Ears.Ast.expr_vars [] e)) exprs

let invariants_read_configs (model : model) =
  reads_configs model (List.map (fun i -> i.inv_predicate) model.invariants)

let rules_read_configs (model : model) =
  reads_configs model
    (List.concat_map
       (fun r ->
         Option.to_list r.guard
         @
         match r.outcome with
         | Transition { updates; commands; _ } ->
             List.map snd updates @ List.concat_map (fun c -> c.cmd_args) commands
         | Reject _ | Ignore _ -> [])
       model.event_rules)
