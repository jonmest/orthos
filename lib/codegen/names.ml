(* --- Shared --- *)

let snake_case = Ears.Case.snake_case
let lower_camel = Ears.Case.lower_camel
let upper_camel = Ears.Case.upper_camel

(* --- Rust --- *)

let rust_keywords =
  [
    "as";
    "async";
    "await";
    "break";
    "const";
    "continue";
    "crate";
    "dyn";
    "else";
    "enum";
    "extern";
    "false";
    "fn";
    "for";
    "if";
    "impl";
    "in";
    "let";
    "loop";
    "match";
    "mod";
    "move";
    "mut";
    "pub";
    "ref";
    "return";
    "self";
    "static";
    "struct";
    "super";
    "trait";
    "true";
    "type";
    "unsafe";
    "use";
    "where";
    "while";
  ]

let rust_ident name =
  let s = snake_case name in
  if List.mem s rust_keywords then s ^ "_" else s

(* --- OCaml --- *)

let ocaml_keywords =
  [
    "and";
    "as";
    "assert";
    "begin";
    "class";
    "constraint";
    "do";
    "done";
    "downto";
    "else";
    "end";
    "exception";
    "external";
    "false";
    "for";
    "fun";
    "function";
    "functor";
    "if";
    "in";
    "include";
    "inherit";
    "initializer";
    "lazy";
    "let";
    "match";
    "method";
    "module";
    "mutable";
    "new";
    "nonrec";
    "object";
    "of";
    "open";
    "or";
    "private";
    "rec";
    "sig";
    "struct";
    "then";
    "to";
    "true";
    "try";
    "type";
    "val";
    "virtual";
    "when";
    "while";
    "with";
  ]

(* --- TypeScript --- *)

let ts_string_lit s = Yojson.Basic.to_string (`String s)

let ts_property ~camel name =
  let name = if camel then lower_camel name else name in
  if name = "tag" then "tag_" else name
