open Ears.Ast

(* What the types of a core's values need from the field parsers *)
type use = Int | Int_key | Bool | String | Enum | State | Ref | Set | Map | Total_map

let rec of_ty = function
  | TInt -> [ Int ]
  | TBool -> [ Bool ]
  | TString -> [ String ]
  | TState _ -> [ State ]
  | TRef _ -> [ Ref ]
  | TEnum _ -> [ Enum ]
  | TNamed n -> of_ty n.named_base
  | TSet t -> Set :: of_ty t
  | TMap (k, v) as t ->
      let total = if is_total_map t then [ Total_map; Enum ] else [] in
      let key = if erase k = TInt then [ Int_key ] else of_ty k in
      (Map :: total) @ key @ of_ty v

let of_types tys = List.concat_map of_ty tys
