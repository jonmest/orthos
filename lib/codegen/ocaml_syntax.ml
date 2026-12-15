open Ears.Ast

let status_module alias = String.capitalize_ascii alias ^ "_status"
let escape_keyword name = if List.mem name Names.ocaml_keywords then name ^ "_" else name
let map_field value = escape_keyword (String.uncapitalize_ascii value)
let handler_field name = escape_keyword (Names.snake_case name)
let config_field = handler_field

let rec ocaml_ty_in ~prefix = function
  | TInt -> "int"
  | TBool -> "bool"
  | TString -> "string"
  | TRef alias -> prefix ^ status_module alias ^ ".t"
  | TState _ -> prefix ^ "state"
  | TEnum e -> prefix ^ e ^ ".t"
  | TNamed n -> prefix ^ n.named_name ^ ".t"
  | TSet t -> Printf.sprintf "%s list" (ocaml_ty_in ~prefix t)
  | TMap (TEnum e, v) -> Printf.sprintf "%s %s%s.map" (ocaml_ty_in ~prefix v) prefix e
  | TMap (k, v) -> Printf.sprintf "(%s * %s) list" (ocaml_ty_in ~prefix k) (ocaml_ty_in ~prefix v)

let ocaml_ty ty = ocaml_ty_in ~prefix:"" ty

let rec raw_ty = function
  | TNamed n -> raw_ty n.named_base
  | TInt -> "int"
  | TBool -> "bool"
  | TString | TState _ | TRef _ | TEnum _ -> "string"
  | TSet t -> Printf.sprintf "%s list" (raw_ty t)
  | TMap (k, v) -> Printf.sprintf "(%s * %s) list" (raw_ty k) (raw_ty v)

let naming = function
  | TState _ -> Some ("status_name", "status_of_name")
  | TRef alias -> Some (status_module alias ^ ".name", status_module alias ^ ".of_name")
  | TEnum e -> Some (e ^ ".name", e ^ ".of_name")
  | TInt | TBool | TString | TNamed _ | TSet _ | TMap _ -> None

let named_maker (n : named) =
  match erase n.named_base with
  | TString -> "of_string"
  | TInt | TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> "of_int"

let wrap_named (n : named) value =
  match n.named_range with
  | Some _ ->
      Printf.sprintf
        "(match %s.%s %s with Ok x -> x | Error e -> invalid_arg (\"a value outside \" ^ e ^ \": \
         the spec's lint reports range-violation\"))"
        n.named_name (named_maker n) value
  | None -> Printf.sprintf "(%s.%s %s)" n.named_name (named_maker n) value

let named_value (n : named) base bad =
  match n.named_range with
  | None -> Printf.sprintf "(Option.map %s.%s (%s))" n.named_name (named_maker n) base
  | Some _ ->
      Printf.sprintf
        "(match Option.map %s.%s (%s) with Some (Ok x) -> Some x | Some (Error _) -> %s; None | \
         None -> None)"
        n.named_name (named_maker n) base
        (bad (describe_named n))
