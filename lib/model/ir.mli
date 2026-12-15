(** The model code generators read: a spec's states, fields, rules and declarations ({!of_spec}). *)

open Ears.Ast

type command_spec = { cmd_spec_name : string; cmd_spec_fields : (string * ty) list }

type event_rule = {
  rule_id : string;
  event : string;
  params : (string * ty) list;
  guard : expr option;
  outcome : outcome;
}
(** An EventDriven rule with its event's declared params *)

type invariant = { inv_rule_id : string; inv_state : string option; inv_predicate : expr }
type forbid_emit = { forbid_rule_id : string; forbid_state : string; forbid_commands : string list }

type sub_machine = {
  sub_alias : string;  (** the import alias, which names the type *)
  sub_states : string list;  (** the imported spec's states *)
}
(** A sub-machine type, as the importing spec sees it: a value of the type is the sub-machine's
    status. *)

type identity = { version : int; hash : string }
(** Which spec, at which version, a core was generated from: persisted records carry it
    ({!Ears.Spec_hash}) *)

type model = {
  sub_machines : sub_machine list;
  enums : enum_decl list;
  types : type_decl list;  (** the named types *)
  configs : config_decl list;
      (** the configuration values, with their [where] elaborated: a generated core receives them
          from the shell *)
  fns : fn_decl list;
      (** the pure functions, with their contracts elaborated: a generated core receives their
          implementation from the shell and checks the contract at every call *)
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

val find_state_field_name : (string * Ears.Ast.ty) list -> string
(** The name of the State-typed field, ["status"] when the spec declares none. *)

val of_spec : ?imported_specs:(string * spec) list -> spec -> model
(** [imported_specs] maps import aliases to the imported specs. Every sub-machine type the spec uses
    must have its imported spec there. *)

(** {1 Queries} *)

val dedup : 'a list -> 'a list
(** The list without repeats, in first-occurrence order *)

val event_params : spec -> string -> (string * ty) list
(** Declared params of an event; the type checker guarantees it is declared *)

val command_fields : model -> string -> (string * ty) list
(** Declared payload fields of an emitted command *)

val rules_by_event : event_rule list -> (string * event_rule list) list
(** Event rules grouped by event, in first-occurrence order of events and rule order within each
    event: the order generated [step]s try them in *)

val sub_machine_states : model -> string -> string list
(** The states of the sub-machine imported under the alias *)

val initial_inputs : model -> (string * ty) list
(** The fields a new entity is created with: all but the state field, the Set and partial Map fields
    (which start empty), and the payload fields of states other than the initial one *)

val enum_values : model -> string -> string list
(** The values of an enum the model declares *)

val initial_conditions : model -> initial -> (string * expr) list
(** What an initial state satisfies, with the ID each violation is reported under: the initial
    predicate, then the invariants of the initial state *)

(** {1 State payloads (state-scoped fields)} *)

val has_payloads : model -> bool

val payload_of : model -> string -> (string * ty) list
(** The fields the state declares in its payload *)

val is_payload_field : model -> string -> bool

val entity_fields : model -> (string * ty) list
(** The fields every state holds, but the status *)

val fields_in : model -> string -> (string * ty) list
(** The fields a state holds, but the status: the entity's, then its payload's *)

val pinned_state : model -> event_rule -> string option
(** The state the rule's guard pins, as the type checker reads it *)

(** How a transition makes the next state. [Keep_variant]: the status does not change (a [stay], a
    move to the state the guard pins, or a spec without payloads), so the payload is kept with the
    updates applied. [Enter]: the rule enters another state, whose fields get [values]: the update,
    or the current value ([None]) of a field every state holds or that the pinned source state
    carries over. *)
type next_state =
  | Keep_variant
  | Enter of { target : string; values : (string * expr option) list }

val next_state : model -> event_rule -> target:target -> updates:(string * expr) list -> next_state

val payload_reads : model -> expr -> string list
(** The payload fields an expression reads *)

val payload_states : model -> event_rule -> string list
(** The states admitted by the rule's guard when the rule uses a payload *)

val payload_state : model -> event_rule -> string option
(** The pinned state, when the rule uses its payload (in its guard, updates or command arguments, or
    by carrying it over) *)

val narrowing_states : model -> event_rule -> string list
(** The states the generated code must narrow to before evaluating the guard *)

val narrowing : model -> event_rule -> string option
(** The state the generated code must narrow to before it evaluates the rule's guard: the pinned
    one, when the rule uses its payload and the guard does not test it first *)

(** {1 Pure functions} *)

val has_fns : model -> bool
(** The model declares pure functions: its generated functions take their implementation. *)

val find_fn : model -> string -> fn_decl option

val calls_fns : model -> expr list -> bool
(** Some of the expressions calls a pure function. *)

val invariants_call_fns : model -> bool
(** Some invariant calls a pure function. *)

val rules_call_fns : model -> bool
(** Some event rule calls a pure function, in its guard, updates or command arguments. *)

val samples : model -> fn_decl -> expr list list
(** Samples of a pure function's arguments for checking an implementation against its contract, as
    literals in its params' order: for an Int small values and the neighbours of every literal the
    contract mentions, every value of a Bool or an enum; at most a thousand. *)

(** {1 Configuration values} *)

val has_configs : model -> bool
(** The model has configuration values: its generated functions take them. *)

val is_config : model -> string -> bool
(** The name is one of the model's configuration values. *)

val invariants_read_configs : model -> bool
(** Some invariant reads a configuration value. *)

val rules_read_configs : model -> bool
(** Some event rule reads a configuration value (in its guard, updates or command arguments). *)
