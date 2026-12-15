{
  open Parser
  exception LexError of string

  (* A rule ID is recognised only at the start of a line, after optional
     indentation; anywhere else a bracket is indexing, as in [m[1]]. [token]
     sees a bracketed word first at column 0; after leading whitespace [indent]
     takes over. *)
  let at_line_start (lexbuf : Lexing.lexbuf) =
    lexbuf.lex_start_p.pos_cnum = lexbuf.lex_start_p.pos_bol

  let rule_id_of_lexeme lexeme = String.sub lexeme 1 (String.length lexeme - 2)

  (* Give back everything after the opening bracket to the lexer *)
  let rewind_to_bracket (lexbuf : Lexing.lexbuf) =
    lexbuf.lex_curr_pos <- lexbuf.lex_start_pos + 1;
    lexbuf.lex_curr_p <-
      { lexbuf.lex_start_p with pos_cnum = lexbuf.lex_start_p.pos_cnum + 1 };
    LBRACKET

  let malformed_rule_id word =
    raise
      (LexError
         (Printf.sprintf
            "malformed rule ID %s: rule IDs use only uppercase letters, digits, '-' and '_'"
            word))
}

let ws = [' ' '\t' '\r']+
let digit = ['0'-'9']
let ident = ['a'-'z' 'A'-'Z' '_']['a'-'z' 'A'-'Z' '0'-'9' '_']*
let rule_id = '[' ['A'-'Z' '0'-'9' '-' '_']+ ']'
let bracketed_word = '[' ['a'-'z' 'A'-'Z' '0'-'9' '-' '_']+ ']'

rule token = parse
  | ws               { if at_line_start lexbuf then indent lexbuf else token lexbuf }
  | '\n'             { Lexing.new_line lexbuf; token lexbuf }
  | "//" [^ '\n']*   { token lexbuf }
  | "import"         { IMPORT }
  | "as"             { AS }
  | "domain"         { DOMAIN }
  | "states"         { STATES }
  | "entity"         { ENTITY }
  | "initial"        { INITIAL }
  | "where"          { WHERE }
  | "terminal"       { TERMINAL }
  | "events"         { EVENTS }
  | "commands"       { COMMANDS }
  | "replies"        { REPLIES }
  | "persists"       { PERSISTS }
  | "irreversible"   { IRREVERSIBLE }
  | "acquires"       { ACQUIRES }
  | "releases"       { RELEASES }
  (* One token: longer than the identifier [at] it starts with *)
  | "at-least-once"  { AT_LEAST_ONCE }
  | "timeout"        { TIMEOUT }
  | "waits"          { WAITS }
  | "indefinitely"   { INDEFINITELY }
  | "define"         { DEFINE }
  | "enum"           { ENUM }
  | "record"         { RECORD }
  | "type"           { TYPE }
  | "const"          { CONST }
  | "config"         { CONFIG }
  | "pure"           { PURE }
  | "requires"       { REQUIRES }
  | "ensures"        { ENSURES }
  | "definitions"    { DEFINITIONS }
  | "all"            { ALL }
  | "any"            { ANY }
  | "Every"          { EVERY }
  | "While"          { WHILE }
  | "When"           { WHEN }
  | "After"          { AFTER }
  | "occurs"         { OCCURS }
  | "if"             { IF }
  | "otherwise"      { OTHERWISE }
  | "the" | "The"    { THE }
  | "system"         { SYSTEM }
  | "transition"     { TRANSITION }
  | "stay"           { STAY }
  | "reject"         { REJECT }
  | "with"           { WITH }
  | "ignore"         { IGNORE }
  | "because"        { BECAUSE }
  | "set"            { SET }
  | "to"             { TO }
  | "emit"           { EMIT }
  | "enter"          { ENTER }
  | "accept"         { ACCEPT }
  | "in"             { IN }
  | "shall"          { SHALL }
  | "have"           { HAVE }
  | "and"            { AND }
  | "or"             { OR }
  | "implies"        { IMPLIES }
  | "not"            { NOT }
  | "Int"            { TINT }
  | "Bool"           { TBOOL }
  | "String"         { TSTRING }
  | "State"          { TSTATE }
  | "Set"            { TSET }
  | "Map"            { TMAP }
  | "true"           { BOOL true }
  | "false"          { BOOL false }
  | "=="             { EQ }
  | "!="             { NEQ }
  | "<="             { LTE }
  | ">="             { GTE }
  | "<"              { LT }
  | ">"              { GT }
  | "+"              { PLUS }
  | "->"             { ARROW }
  | "-"              { MINUS }
  | "*"              { STAR }
  | "/"              { SLASH }
  | "%"              { PERCENT }
  | "="              { ASSIGN }
  | "::"             { DCOLON }
  | ".."             { DOTDOT }
  | "|"              { PIPE }
  | "{"              { LBRACE }
  | "}"              { RBRACE }
  | "("              { LPAREN }
  | ")"              { RPAREN }
  | "["              { LBRACKET }
  | "]"              { RBRACKET }
  | ":"              { COLON }
  | ","              { COMMA }
  | "." (ident as f) { MEMBER f }
  | "."              { DOT }
  | "@"              { AT }
  | '"' ([^ '"' '\n']* as s) '"' { STRING s }
  | rule_id as id    { if at_line_start lexbuf then RULE_ID (rule_id_of_lexeme id) else rewind_to_bracket lexbuf }
  | bracketed_word as w { if at_line_start lexbuf then malformed_rule_id w else rewind_to_bracket lexbuf }
  | digit+ as n      { INT (int_of_string n) }
  | ident as s       { IDENT s }
  | eof              { EOF }
  | _ as c           { raise (LexError (Printf.sprintf "Unexpected char: %c" c)) }

(* Leading whitespace of a line: a rule ID may follow *)
and indent = parse
  | ws               { indent lexbuf }
  | rule_id as id    { RULE_ID (rule_id_of_lexeme id) }
  | bracketed_word as w { malformed_rule_id w }
  | ""               { token lexbuf }

{
  (* The tokens of a migration file: a spec's, plus keywords that are
     reserved only there, so that specs may still use them as names *)
  let migration_token lexbuf =
    match token lexbuf with
    | IDENT "migration" -> MIGRATION
    | IDENT "from" -> FROM
    | IDENT "drop" -> DROP
    | IDENT "field" -> FIELD
    | IDENT "host" -> HOST
    | t -> t

  (* The tokens of an equivalence map file: a migration file's, plus the
     keywords only it reserves *)
  let equivalence_token lexbuf =
    match migration_token lexbuf with
    | IDENT "equivalence" -> EQUIVALENCE
    | IDENT "reverse" -> REVERSE
    | t -> t

  (* The tokens of a system file: a spec's, plus keywords that are
     reserved only there, and [.f] right after an expression as one token
     (the dot that ends a rule is followed by a space, a line end or the
     end of the file) *)
  let system_token lexbuf =
    match token lexbuf with
    | IDENT "one" -> ONE
    | IDENT "many" -> MANY
    | IDENT "by" -> BY
    | IDENT "on" -> ON
    | IDENT "via" -> VIA
    | IDENT "per" -> PER
    | IDENT "create" -> CREATE
    | IDENT "step" -> STEP
    | IDENT "it" -> IT
    | IDENT "every" -> EVERY
    | IDENT "count" -> COUNT
    | IDENT "sum" -> SUM
    | t -> t
}
