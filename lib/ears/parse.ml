(* Entry points that turn lexer and parser exceptions into located errors *)

type error = { line : int; col : int; message : string }

let position_of (p : Lexing.position) = (p.pos_lnum, p.pos_cnum - p.pos_bol + 1)

let of_lexbuf entry token (lexbuf : Lexing.lexbuf) =
  try Ok (entry token lexbuf) with
  | Lexer.LexError msg ->
      let line, col = position_of (Lexing.lexeme_start_p lexbuf) in
      Error { line; col; message = msg }
  | Grammar_error.Error { pos; message } ->
      let line, col = position_of pos in
      Error { line; col; message }
  | Parser.Error ->
      let line, col = position_of (Lexing.lexeme_start_p lexbuf) in
      let message =
        match Lexing.lexeme lexbuf with
        | "" -> "syntax error: unexpected end of file"
        | tok -> Printf.sprintf "syntax error at %S" tok
      in
      Error { line; col; message }

let of_file parse (path : string) =
  let ic = open_in path in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () ->
      let lexbuf = Lexing.from_channel ic in
      Lexing.set_filename lexbuf path;
      parse lexbuf)

let source_of_lexbuf = of_lexbuf Parser.source Lexer.token
let source_of_string (src : string) = source_of_lexbuf (Lexing.from_string src)
let source_of_file = of_file source_of_lexbuf

(* A definitions file where a spec is expected *)
let only_spec = function
  | Ok (Ast.Spec spec) -> Ok spec
  | Ok (Ast.Definitions _) ->
      Error
        {
          line = 1;
          col = 1;
          message =
            "this is a definitions file, not a spec: import it from a spec (import \"...\" as \
             name) and use its names as name::...";
        }
  | Error e -> Error e

let spec_of_string src = only_spec (source_of_string src)
let spec_of_file path = only_spec (source_of_file path)
let migration_of_lexbuf = of_lexbuf Parser.migration Lexer.migration_token
let migration_of_string (src : string) = migration_of_lexbuf (Lexing.from_string src)
let migration_of_file = of_file migration_of_lexbuf
let equivalence_of_lexbuf = of_lexbuf Parser.equivalence Lexer.equivalence_token
let equivalence_of_string (src : string) = equivalence_of_lexbuf (Lexing.from_string src)
let equivalence_of_file = of_file equivalence_of_lexbuf
let system_of_lexbuf = of_lexbuf Parser.system_file Lexer.system_token
let system_of_string (src : string) = system_of_lexbuf (Lexing.from_string src)
let system_of_file = of_file system_of_lexbuf
let string_of_error ~file e = Printf.sprintf "%s:%d:%d: %s" file e.line e.col e.message
