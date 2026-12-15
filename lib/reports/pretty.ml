open Ears.Ast

let rec pretty_ty = function
  | TInt -> "Integer"
  | TBool -> "Boolean"
  | TString -> "String"
  | TState _ -> "State"
  | TSet t -> Printf.sprintf "Set of %s" (pretty_ty t)
  | TMap ((TEnum _ as k), v) ->
      Printf.sprintf "Map (%s → %s), every key" (pretty_ty k) (pretty_ty v)
  | TMap (k, v) -> Printf.sprintf "Map (%s → %s)" (pretty_ty k) (pretty_ty v)
  | TRef name -> Printf.sprintf "%s (sub-machine)" name
  | TEnum name -> name
  | TNamed n -> describe_named n

let pretty_cmd (c : command_emit) =
  match c.cmd_args with
  | [] -> c.cmd_name
  | args -> Printf.sprintf "%s(%s)" c.cmd_name (List.map string_of_expr args |> String.concat ", ")

(* Free text in a Markdown table cell: a [|] would end the cell *)
let table_text s = String.split_on_char '|' s |> String.concat "\\|"
