(** A trace of a system, decoded against its product: a JSON object with a list of ["states"], each
    keyed by component. A singleton is its record (its [status] and the fields that exist in it); a
    population is an object from each member's key to its record, and a member absent from it does
    not exist. Every state after the first names the event that led to it in ["#meta"]: a system
    event as [{"event": E, "params": {...}}], where a per-member param is an object from each
    member's key to its value; a member's own event with its ["component"] and, for a population,
    its ["key"]. Configuration values are in ["config"], by component. *)

type fields = (string * Traces.Trace.value) list
(** A record by field, the status as the value of the product's enum of the member's states. *)

type state = {
  singletons : (string * fields) list;
  members : (string * (Traces.Trace.value * fields) list) list;  (** by population, by key *)
}

type event =
  | System of {
      name : string;
      params : (string * Traces.Trace.value) list;
      per : (string * string * (Traces.Trace.value * Traces.Trace.value) list) list;
          (** each per-member param, its population and its values by key *)
    }
  | Own of {
      comp : string;
      key : Traces.Trace.value option;
      name : string;
      params : (string * Traces.Trace.value) list;
    }

type t = {
  config : (string * fields) list;  (** by component *)
  initial : state;
  steps : (event * state) list;  (** each event and the state it leads to *)
}

type error = { at : int option;  (** the state, when the problem is in one *) message : string }

val parse : Product.t -> string -> (t, error) result
(** The trace, or the first thing in it that the product does not declare or type. *)
