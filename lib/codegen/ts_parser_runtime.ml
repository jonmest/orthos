module L = Layout

(* The validation helpers shared by [parseEvent] and [restore]: only those
   the model, its events and its migrations use are emitted. *)

module Helper = struct
  type t =
    | Record_guards
    | Field_types
    | Decimal_pattern
    | Int_field
    | Int_key
    | Bool_field
    | String_field
    | Named_field
    | One_of
    | Enum_field
    | State_field
    | Set_field
    | Map_field
    | Total_map_field

  (* In emission order *)
  let all =
    [
      Record_guards;
      Field_types;
      Decimal_pattern;
      Int_field;
      Int_key;
      Bool_field;
      String_field;
      Named_field;
      One_of;
      Enum_field;
      State_field;
      Set_field;
      Map_field;
      Total_map_field;
    ]

  let source ~(mode : Ts_syntax.mode) = function
    | Record_guards -> Runtime.ts_record_guards
    | Field_types -> Runtime.ts_field_types
    | Decimal_pattern -> Runtime.ts_decimal_pattern
    | Int_field -> (
        match mode.numbers with
        | Number -> Runtime.ts_parse_int_number
        | Bigint -> Runtime.ts_parse_int_bigint)
    | Int_key -> Runtime.ts_parse_int_key
    | Bool_field -> Runtime.ts_parse_bool
    | String_field -> Runtime.ts_parse_string
    | Named_field -> Runtime.ts_parse_named
    | One_of -> Runtime.ts_parse_one_of
    | Enum_field -> Runtime.ts_parse_enum
    | State_field -> Runtime.ts_parse_state_field
    | Set_field -> Runtime.ts_parse_set
    | Map_field -> Runtime.ts_parse_map
    | Total_map_field -> Runtime.ts_parse_total_map
end

type helper = Helper.t

(* The helpers a core needs. [uses] are those of everything parsed, [persist_uses]
   of what [restore] reads, [ev_uses] of what [parseEvent] reads. *)
let helpers ~uses ~persist_uses ~ev_uses ~has_named =
  let open Ts_uses in
  let any_of used wanted = List.exists (fun u -> List.mem u used) wanted in
  let needed : Helper.t -> bool = function
    | Record_guards -> true
    | Field_types -> true
    | Decimal_pattern -> any_of uses [ Int; Int_key ]
    | Int_field -> List.mem Int uses
    | Int_key -> List.mem Int_key uses
    | Bool_field -> List.mem Bool uses
    | String_field -> List.mem String uses
    | Named_field -> has_named
    | One_of -> any_of persist_uses [ Enum; State; Ref; Total_map ]
    | Enum_field -> any_of ev_uses [ Enum; Total_map ]
    | State_field -> any_of ev_uses [ State; Ref ]
    | Set_field -> List.mem Set uses
    | Map_field -> any_of uses [ Map; Total_map ]
    | Total_map_field -> List.mem Total_map uses
  in
  List.filter needed Helper.all

let runtime ~mode helpers =
  let helper h = L.concat [ L.text (Helper.source ~mode h); L.blank ] in
  L.concat
    [
      L.line "// --- Internal validation helpers -------------------------------------------";
      L.blank;
      L.concat (List.map helper helpers);
    ]
