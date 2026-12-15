open Ears
module S = System_ast

let param (p : S.param) =
  match p.per with
  | Some pop -> Printf.sprintf "per %s %s: %s" pop p.param_name (Ast.string_of_ty p.param_ty)
  | None -> Printf.sprintf "%s: %s" p.param_name (Ast.string_of_ty p.param_ty)

let event (e : S.event) =
  match e.ev_params with
  | [] -> e.ev_name
  | ps -> Printf.sprintf "%s(%s)" e.ev_name (String.concat ", " (List.map param ps))

let component (c : S.component) =
  match c.kind with
  | One -> Printf.sprintf "one %s: %s" c.name c.spec_alias
  | Many { key; parent } ->
      Printf.sprintf "many %s: %s by %s%s" c.name c.spec_alias (Ast.string_of_ty key)
        (match parent with
        | Some p -> Printf.sprintf " on %s via %s" p.parent_pop p.via
        | None -> "")

let lines source = Array.of_list (String.split_on_char '\n' source)
let rule lines (r : S.rule) = Review_model.source_text lines ~id:r.id ~line:r.line
let invariant lines (i : S.invariant) = Review_model.source_text lines ~id:i.inv_id ~line:i.inv_line
