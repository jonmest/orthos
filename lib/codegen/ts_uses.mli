(** What the types of a core's values need from the field parsers of the generated runtime. *)

type use = Int | Int_key | Bool | String | Enum | State | Ref | Set | Map | Total_map

val of_types : Ears.Ast.ty list -> use list
(** The uses of the types, with repeats. A map keyed by an [Int] needs [Int_key] and one keyed by an
    enum with a value for every key [Total_map] and [Enum]. *)
