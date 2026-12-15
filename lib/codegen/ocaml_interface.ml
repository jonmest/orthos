open Ears.Ast
open Model.Ir
open Ocaml_syntax
open Layout

(* The interface of the core: the same declarations as the implementation, with [state] and the
   configuration abstract or private. *)

(* --- Types --- *)

let sub_machine_sig (sub : sub_machine) =
  concat
    [
      linef "module %s : sig" (status_module sub.sub_alias);
      line "  type t =";
      concat (List.map (fun s -> linef "    | %s" s) sub.sub_states);
      line "  val name : t -> string";
      line "  val of_name : string -> t option";
      line "end";
      blank;
    ]

let enum_sig (e : enum_decl) =
  concat
    [
      linef "module %s : sig" e.enum_name;
      line "  type t =";
      concat (List.map (fun v -> linef "    | %s" v) e.enum_values);
      line "  val all : t list";
      linef "  type 'a map = { %s }"
        (String.concat "; " (List.map (fun v -> map_field v ^ " : 'a") e.enum_values));
      line "  val get : 'a map -> t -> 'a";
      line "  val put : 'a map -> t -> 'a -> 'a map";
      line "  val make : (t -> 'a) -> 'a map";
      line "  val name : t -> string";
      line "  val of_name : string -> t option";
      line "end";
      blank;
    ]

let sub_and_enum_sigs ~(model : model) =
  concat (List.map sub_machine_sig model.sub_machines @ List.map enum_sig model.enums)

let status_sig states =
  concat
    [
      line "type status =";
      concat (List.map (fun s -> linef "  | %s" s) states);
      blank;
      line "val status_name : status -> string";
      line "val status_of_name : string -> status option";
      blank;
    ]

let named_sigs ~(model : model) =
  concat
    (List.map (fun d -> concat [ Ocaml_types.named_sig ~tail:"" d.type_named; blank ]) model.types)

(* The state is abstract, with read-only getters (GEN-02) *)
let state_sig ~(model : model) =
  concat
    [
      when_ (has_payloads model) (fun () ->
          concat
            [
              line "(* The status, with the fields that exist only in it *)";
              line "module Payload : sig";
              indent ~by:2 (Ocaml_types.payload_body ~model);
              line "end";
              blank;
            ]);
      line "type state";
      blank;
      line "val status : state -> status";
      when_ (has_payloads model) (fun () -> line "val payload : state -> Payload.t");
      concat
        (List.map
           (fun (f, ty) -> linef "val %s : state -> %s" f (ocaml_ty ty))
           (Ocaml_types.record_fields model));
      blank;
    ]

(* --- Events, commands, outcomes --- *)

let events_sig ~(model : model) =
  concat
    [
      Ocaml_events.event_type ~model;
      blank;
      line "val event_name : event -> string";
      blank;
      text
        {|module Event_error : sig
  type t =
    | Unknown_event of string
    | Missing_field of string
    | Bad_field of { field : string; expected : string }
    | Unknown_enum of { field : string; enum_name : string; value : string }
    | Unknown_state of { field : string; value : string }
end

type event_error = Event_error.t

module Raw_event : sig
  type value =
    | Int of int
    | Bool of bool
    | String of string
    | List of value list
    | Map of (value * value) list

  type t = {
    tag : string;
    fields : (string * value) list;
  }
end

type raw_event = Raw_event.t

val parse_event : raw_event -> (event, event_error list) result
|};
      blank;
    ]

let commands_sig ~(model : model) =
  if model.commands = [] then
    text
      {|type command = NoCommand

val command_name : command -> string

type 'r command_handlers = unit

val run_command : 'r command_handlers -> command -> 'r
|}
  else
    concat
      [
        Ocaml_commands.command_type ~model;
        line "val command_name : command -> string";
        blank;
        Ocaml_commands.handlers_type ~model;
        line "val run_command : 'r command_handlers -> command -> 'r";
      ]

let outcome_sig ~(model : model) =
  concat
    [
      Ocaml_outcome.outcome_type ~model;
      text
        {|val state_of_outcome : outcome -> state

module Audit_record : sig
  type t = {
    domain : string;
    version : int;
    entity_id : string;
    event : string;
    outcome : string;
    rule_id : string option;
    reason : string option;
    from_state : string;
    to_state : string;
    commands : string list;
  }
end

type audit_record = Audit_record.t

val audit_otel_attributes : audit_record -> (string * string) list
val to_audit_record : string -> state -> event -> outcome -> audit_record
|};
      blank;
    ]

(* --- Configuration and creation --- *)

(* The fields of the configuration are read-only outside [configure] *)
let config_sig ~(model : model) =
  concat
    [
      line "type config = private {";
      indent ~by:2
        (concat
           (List.map
              (fun c -> linef "%s : %s;" (config_field c.config_name) (ocaml_ty c.config_ty))
              model.configs));
      line "}";
      blank;
      line "type config_error = Config of string";
      blank;
      linef "val configure : %s -> (config, config_error list) result"
        (String.concat " -> "
           (List.map
              (fun c -> Printf.sprintf "%s:%s" (config_field c.config_name) (ocaml_ty c.config_ty))
              model.configs));
      blank;
    ]

let create_sig ~(model : model) =
  let context =
    (if has_configs model then [ "config" ] else []) @ if has_fns model then [ "functions" ] else []
  in
  let args =
    match (initial_inputs model, context) with
    | [], [] -> "unit"
    | fs, context ->
        List.map (fun (f, ty) -> Printf.sprintf "%s:%s" f (ocaml_ty ty)) fs @ context
        |> String.concat " -> "
  in
  concat [ linef "val create : %s -> (state, restore_error list) result" args; blank ]

(* --- Persistence --- *)

let spec_sig =
  text {|module Spec : sig
  val name : string
  val version : int
  val hash : string
end
|}

let raw_sig ~model =
  concat
    [
      line "module Raw : sig";
      line "  type t = {";
      indent ~by:4 (Ocaml_restore.raw_fields ~model);
      line "  }";
      line "end";
    ]

let frozen_sig (h : Migration_chain.hop) =
  let old = h.old_model in
  concat
    [
      linef "module V%d : sig" (Migration_chain.old_version h);
      indent ~by:2
        (concat
           [
             spec_sig;
             blank;
             line "type status =";
             concat (List.map (fun s -> linef "  | %s" s) old.states);
             line "val status_name : status -> string";
             line "val status_of_name : string -> status option";
             blank;
             sub_and_enum_sigs ~model:old;
             (if has_payloads old then
                concat
                  [
                    line "module Payload : sig";
                    indent ~by:2 (Ocaml_types.payload_body ~model:old);
                    line "end";
                    blank;
                    Ocaml_types.state_record ~model:old;
                    line "val status : state -> status";
                    blank;
                  ]
              else Ocaml_types.state_record ~model:old);
             raw_sig ~model:old;
           ]);
      line "end";
      blank;
    ]

let host_sig ~migrations =
  concat
    [
      line "module Migration_host : sig";
      indent ~by:2 (Ocaml_migrations.host_type ~migrations);
      line "end";
      blank;
    ]

let raw_state_sig ~migrations (identity : identity) =
  concat
    [
      line "type raw_state =";
      concat
        (List.map
           (fun h ->
             let v = Migration_chain.old_version h in
             linef "  | V%d of V%d.Raw.t" v v)
           migrations);
      linef "  | V%d of Raw.t" identity.version;
      blank;
    ]

let context_arrow ~model =
  (if has_configs model then "config -> " else "") ^ if has_fns model then "functions -> " else ""

let migrate_sig ~model ~migrations idx (h : Migration_chain.hop) =
  let v = Migration_chain.old_version h in
  linef "val migrate_from_v%d : V%d.state -> %s%s(Restored.t, restore_error list) result" v v
    (if Ocaml_migrations.tail_uses_host migrations idx then "Migration_host.t -> " else "")
    (context_arrow ~model)

let persisted_sig ~model ~migrations (identity : identity) =
  let has_migrations = migrations <> [] in
  let has_host = Migration_chain.host_methods migrations <> [] in
  concat
    [
      spec_sig;
      blank;
      raw_sig ~model;
      blank;
      line "module Restored : sig";
      line "  type t = { state : state; migrated : string list }";
      line "end";
      blank;
      when_ has_migrations (fun () ->
          concat
            [
              concat (List.map frozen_sig migrations);
              when_ has_host (fun () -> host_sig ~migrations);
              concat (List.mapi (migrate_sig ~model ~migrations) migrations);
              blank;
              raw_state_sig ~migrations identity;
            ]);
      line "module Persisted : sig";
      line "  type t = {";
      line "    spec : string option;";
      line "    version : int option;";
      line "    hash : string option;";
      linef "    state : %s option;" (if has_migrations then "raw_state" else "Raw.t");
      line "  }";
      line "end";
      blank;
      line "val encode : state -> Persisted.t";
      linef "val restore : Persisted.t -> %s%s(Restored.t, restore_error list) result"
        (if has_host then "Migration_host.t -> " else "")
        (context_arrow ~model);
      blank;
    ]

let generate ?(migrations = []) (model : model) =
  let migrations = Migration_chain.frozen migrations in
  concat
    [
      line "(* DO NOT EDIT — generated by orthos gen --target ocaml *)";
      linef "(* Domain: %s *)" model.domain;
      blank;
      line "exception Int_overflow of string";
      blank;
      status_sig model.states;
      sub_and_enum_sigs ~model;
      named_sigs ~model;
      state_sig ~model;
      events_sig ~model;
      commands_sig ~model;
      blank;
      when_ (has_fns model) (fun () -> Ocaml_fns.interface ~model);
      outcome_sig ~model;
      when_ (has_configs model) (fun () -> config_sig ~model);
      Ocaml_invariants.restore_error_type ~has_migrations:(migrations <> []) ~model;
      create_sig ~model;
      persisted_sig ~model ~migrations model.identity;
      linef "val step : state -> event -> %soutcome" (context_arrow ~model);
    ]
