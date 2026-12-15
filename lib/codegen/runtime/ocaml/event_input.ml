(* Why [parse_event] refuses raw input *)
module Event_error = struct
  type t =
    | Unknown_event of string
    | Missing_field of string
    | Bad_field of { field : string; expected : string }
    | Unknown_enum of { field : string; enum_name : string; value : string }
    | Unknown_state of { field : string; value : string }
end

type event_error = Event_error.t

(* A raw untyped event passed to [parse_event] *)
module Raw_event = struct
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
