open Ears.Ast

let clean_rust_local ~reserved name =
  let rec pick s =
    if List.mem s reserved || List.mem s Names.rust_keywords then pick (s ^ "_") else s
  in
  pick name

let field_assign ~field ~local =
  if field = local then field else Printf.sprintf "%s: %s" field local

(* A sub-machine value is its status (BUG-08): an enum of the imported
   spec's states, declared in the importing core *)
let status_enum alias = Names.upper_camel alias ^ "Status"

(* A map keyed by enum [e] holds every key: a fixed array indexed by it *)
let total_map e = e ^ "Map"

let rec rust_ty_in ~prefix = function
  | TInt -> "i64"
  | TBool -> "bool"
  | TString -> "String"
  | TRef alias -> prefix ^ status_enum alias
  | TState _ -> prefix ^ "Status"
  | TEnum e -> prefix ^ e
  | TNamed n -> prefix ^ n.named_name
  | TSet t -> Printf.sprintf "Vec<%s>" (rust_ty_in ~prefix t)
  | TMap (TEnum e, v) -> Printf.sprintf "%s%s<%s>" prefix (total_map e) (rust_ty_in ~prefix v)
  | TMap (k, v) ->
      Printf.sprintf "std::collections::BTreeMap<%s, %s>" (rust_ty_in ~prefix k)
        (rust_ty_in ~prefix v)

let rust_ty ty = rust_ty_in ~prefix:"" ty

(* A Rust string literal. OCaml's %S escapes non-ASCII bytes as decimal
   \ddd, which Rust rejects; Rust takes UTF-8 source as is. *)
let string_lit s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (function
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | c when Char.code c < 0x20 || c = '\x7f' -> Printf.bprintf buf "\\u{%x}" (Char.code c)
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

(* The type whose [name] and [from_name] convert a named value *)
let named_type = function
  | TState _ -> Some "Status"
  | TRef alias -> Some (status_enum alias)
  | TEnum e -> Some e
  | TInt | TBool | TString | TNamed _ | TSet _ | TMap _ -> None

type if_wrapping = Operators | Operators_and_negated_group

let split_condition cond =
  let n = String.length cond in
  let part start stop = String.trim (String.sub cond start (stop - start)) in
  let rec scan i ~depth ~in_str ~start ~pending ~parts =
    if i >= n then List.rev ((pending, part start n) :: parts)
    else
      let c = cond.[i] in
      let continue_at j ~depth ~in_str = scan j ~depth ~in_str ~start ~pending ~parts in
      let split op =
        let stop = i + String.length op in
        scan stop ~depth ~in_str ~start:stop ~pending:op ~parts:((pending, part start i) :: parts)
      in
      if in_str then
        if c = '\\' then continue_at (i + 2) ~depth ~in_str
        else continue_at (i + 1) ~depth ~in_str:(c <> '"')
      else
        match c with
        | '"' -> continue_at (i + 1) ~depth ~in_str:true
        | '(' | '[' | '{' -> continue_at (i + 1) ~depth:(depth + 1) ~in_str
        | ')' | ']' | '}' -> continue_at (i + 1) ~depth:(depth - 1) ~in_str
        | '&' when depth = 0 && i + 1 < n && cond.[i + 1] = '&' -> split "&&"
        | '|' when depth = 0 && i + 1 < n && cond.[i + 1] = '|' -> split "||"
        | _ -> continue_at (i + 1) ~depth ~in_str
  in
  scan 0 ~depth:0 ~in_str:false ~start:0 ~pending:"" ~parts:[]

let operator_lines parts =
  List.mapi
    (fun i (op, part) ->
      if i = 0 then Layout.line ("if " ^ part) else Layout.line (op ^ " " ^ part) |> Layout.indent)
    parts

let broken_if ~wrapping ~flat cond =
  let parts = split_condition cond in
  let negated_group =
    if
      String.length cond >= 4
      && cond.[0] = '!'
      && cond.[1] = '('
      && cond.[String.length cond - 1] = ')'
    then Some (String.sub cond 2 (String.length cond - 3))
    else None
  in
  match (parts, wrapping, negated_group) with
  | _ :: _ :: _, (Operators | Operators_and_negated_group), _ ->
      Layout.concat (operator_lines parts @ [ Layout.line "{" ])
  | _, Operators_and_negated_group, Some inner -> (
      match split_condition inner with
      | [] | [ _ ] -> Layout.line flat
      | inner_parts ->
          let lines =
            List.mapi
              (fun i (op, part) -> Layout.line (if i = 0 then part else op ^ " " ^ part))
              inner_parts
          in
          Layout.concat
            [ Layout.line "if !("; Layout.indent (Layout.concat lines); Layout.line ") {" ])
  | _, (Operators | Operators_and_negated_group), _ -> Layout.line flat

let if_header ?(wrapping = Operators_and_negated_group) cond =
  let flat = "if " ^ cond ^ " {" in
  Layout.fit ~flat (broken_if ~wrapping ~flat cond)

let brace_lit ?(prefix = "") ?(suffix = "") head fields =
  let flat = Printf.sprintf "%s%s { %s }%s" prefix head (String.concat ", " fields) suffix in
  Layout.fit ~flat
    (Layout.concat
       [
         Layout.line (Printf.sprintf "%s%s {" prefix head);
         Layout.indent (Layout.concat (List.map (fun f -> Layout.line (f ^ ",")) fields));
         Layout.line ("}" ^ suffix);
       ])

let braces ?(footer = "}") header body =
  Layout.concat [ Layout.text header; Layout.indent body; Layout.line footer ]

let docs lines = Layout.concat (List.map (fun l -> Layout.line ("/// " ^ l)) lines)
let tuple = function [ x ] -> x | xs -> "(" ^ String.concat ", " xs ^ ")"
let textf fmt = Printf.ksprintf Layout.text fmt

let blank_separated items =
  Layout.concat
    (List.concat
       (List.mapi (fun i item -> if i = 0 then [ item ] else [ Layout.blank; item ]) items))

let fragment layout =
  let s = Layout.render layout in
  String.sub s 0 (String.length s - 1)

let if_else cond then_ else_ =
  Layout.concat
    [
      Layout.text (Printf.sprintf "if %s {" cond);
      Layout.indent then_;
      Layout.line "} else {";
      Layout.indent else_;
      Layout.line "}";
    ]
