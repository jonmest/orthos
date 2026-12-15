open Ears.Ast

(* A sub-machine value is its status (BUG-08): a union of the imported
   spec's state names, declared in the importing core *)
let status_type alias = alias ^ "Status"

(* Int is a mathematical (unbounded) integer, as in Z3, so it
   maps to bigint: JS `number` is a float and silently loses precision
   past 2^53. Records cannot be keyed by bigint, so Int-keyed maps use
   the key's decimal string; see [Ts_expr.map_key]. *)
type int_repr = Bigint | Number

(* With --ts-camel-case, .orthos field and parameter names become
   lowerCamelCase TS properties, as an idiomatic JS core would have them.
   Persisted records keep the spec's names, so the wire format does not
   change; see [ts_field] and the codec. *)
type mode = { numbers : int_repr; camel_case : bool }

let mode_of_flags ~use_number ~camel =
  { numbers = (if use_number then Number else Bigint); camel_case = camel }

let rec ts_ty_in ~mode ~prefix = function
  | TInt -> ( match mode.numbers with Number -> "number" | Bigint -> "bigint")
  | TBool -> "boolean"
  | TString -> "string"
  | TState _ -> "string"
  | TRef alias -> prefix ^ status_type alias
  | TEnum e -> prefix ^ e
  | TNamed n -> prefix ^ n.named_name
  | TSet t -> Printf.sprintf "readonly %s[]" (ts_ty_in ~mode ~prefix t)
  | TMap (k, v) when erase k = TInt ->
      Printf.sprintf "Readonly<Record<string, %s>>" (ts_ty_in ~mode ~prefix v)
  | TMap (k, v) ->
      Printf.sprintf "Readonly<Record<%s, %s>>" (ts_ty_in ~mode ~prefix k)
        (ts_ty_in ~mode ~prefix v)

let ts_ty ~mode = ts_ty_in ~mode ~prefix:""

(* The TS property name of a spec field or parameter. `tag` stays reserved:
   it names the status in the generated unions. *)
let ts_field ~mode name = Names.ts_property ~camel:mode.camel_case name
let string_lit = Names.ts_string_lit

let int_lit ~mode n =
  match mode.numbers with
  | Number -> if n < 0 then Printf.sprintf "(%d)" n else string_of_int n
  | Bigint -> if n < 0 then Printf.sprintf "(%dn)" n else Printf.sprintf "%dn" n

let int_of_number ~mode e =
  match mode.numbers with Number -> e | Bigint -> Printf.sprintf "BigInt(%s)" e

(* Generated code should read like a person wrote it: literals and
   variants stay on one line when they fit, and wrap one field per line
   when they do not. *)

(* Split a condition at its top-level `&&`/`||`, leaving nested
   parentheses, brackets, braces and string literals intact. *)
let split_condition cond =
  let n = String.length cond in
  let part ~start stop = String.trim (String.sub cond start (stop - start)) in
  let doubled i c = i + 1 < n && cond.[i + 1] = c in
  let rec scan i ~start ~depth ~in_str ~pending parts =
    if i >= n then List.rev ((pending, part ~start n) :: parts)
    else
      let continue ?(depth = depth) ?(in_str = in_str) step =
        scan (i + step) ~start ~depth ~in_str ~pending parts
      in
      let split op =
        let parts = (pending, part ~start i) :: parts in
        scan (i + 2) ~start:(i + 2) ~depth ~in_str ~pending:op parts
      in
      match cond.[i] with
      | '\\' when in_str -> continue 2
      | '"' -> continue ~in_str:(not in_str) 1
      | _ when in_str -> continue 1
      | '(' | '[' | '{' -> continue ~depth:(depth + 1) 1
      | ')' | ']' | '}' -> continue ~depth:(depth - 1) 1
      | '&' when depth = 0 && doubled i '&' -> split "&&"
      | '|' when depth = 0 && doubled i '|' -> split "||"
      | _ -> continue 1
  in
  scan 0 ~start:0 ~depth:0 ~in_str:false ~pending:"" []

module L = Layout

(* [opening ^ cond ^ closing] as one line when it fits, else [opening], one
   line per top-level `&&`/`||` operand of [cond], and [closing]. A condition
   with a single operand cannot be split, so it stays on one line. *)
let wrapped ~opening ~closing cond =
  let flat = opening ^ cond ^ closing in
  match split_condition cond with
  | [] | [ _ ] -> L.line flat
  | operands ->
      let operand i (op, part) = L.line (if i = 0 then part else op ^ " " ^ part) in
      L.fit ~flat
        (L.concat
           [
             L.line opening; L.indent ~by:2 (L.concat (List.mapi operand operands)); L.line closing;
           ])

let if_head cond = wrapped ~opening:"if (" ~closing:") {" cond
let if_not_head expr = wrapped ~opening:"if (!(" ~closing:")) {" expr
let block head body = L.concat [ head; L.indent ~by:2 body; L.line "}" ]
let push_error_if ~cond ~item = block (if_head cond) (L.linef "errors.push(%s);" item)
let push_error_unless ~expr ~item = block (if_not_head expr) (L.linef "errors.push(%s);" item)

(* A braced list on one line when its [{ a, b }] fits the width, else one field
   per line, the closing brace [brace_indent] columns in. The width rule has
   always counted [lead] columns before the braces and [extra] after them, not
   the whole line ([prefix] and [suffix]), and the output keeps that. *)
let braced ~sep ~lead ~extra ~brace_indent ~prefix ~suffix fields =
  let inline = "{ " ^ String.concat (sep ^ " ") fields ^ " }" in
  L.fit
    ~measure:(lead + String.length inline + extra)
    ~flat:(prefix ^ inline ^ suffix)
    (L.concat
       [
         L.line (prefix ^ "{");
         L.indent ~by:(brace_indent + 2) (L.concat (List.map (fun f -> L.line (f ^ sep)) fields));
         L.indent ~by:brace_indent (L.line ("}" ^ suffix));
       ])

(* An object literal [prefix{ a, b }suffix], on one line when the braces fit. *)
let object_lit ?(prefix = "") ?(suffix = "") fields =
  braced ~sep:"," ~lead:0 ~extra:0 ~brace_indent:0 ~prefix ~suffix fields

(* A `{ readonly x: T }` type [prefix{ a; b }suffix]. The width rule counts the
   [prefix] too, and [extra] more columns that follow the closing brace. When
   wrapped, the fields and the closing brace are indented by the width of the
   [prefix]. *)
let object_type ?(extra = 0) ?(prefix = "") ?(suffix = "") fields =
  let lead = String.length prefix in
  braced ~sep:";" ~lead ~extra ~brace_indent:lead ~prefix ~suffix fields

(* One variant of a union, given what ends its line: [;] for the last *)
type variant = suffix:string -> L.t

let variant text ~suffix = L.line ("| " ^ text ^ suffix)

(* [export type name =] and one line per variant, [;] ending the last. *)
let union_type name (variants : variant list) =
  let last = List.length variants - 1 in
  let line i (v : variant) = v ~suffix:(if i = last then ";" else "") in
  L.concat [ L.linef "export type %s =" name; L.indent ~by:2 (L.concat (List.mapi line variants)) ]

(* A union variant that is an object type with one field per line *)
let object_variant fields : variant =
 fun ~suffix ->
  L.concat
    [
      L.line "| {";
      L.indent ~by:4 (L.concat (List.map (fun f -> L.line (f ^ ";")) fields));
      L.indent ~by:2 (L.line ("}" ^ suffix));
    ]

(* A parameter list, one per line, without a comma after the last *)
let parameters params =
  let last = List.length params - 1 in
  L.concat (List.mapi (fun i p -> L.line (if i = last then p else p ^ ",")) params)
