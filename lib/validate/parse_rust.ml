open Core_ir

type tok =
  | Ident of string
  | Str of string
  | Int of int
  | LBrace
  | RBrace
  | LParen
  | RParen
  | LBracket
  | RBracket
  | Colon2
  | Colon
  | Semi
  | Comma
  | Dot2
  | Dot
  | Eq2
  | Neq
  | Eq
  | Lt
  | Lte
  | Gt
  | Gte
  | And2
  | Amp
  | Or2
  | Bang
  | Plus
  | Minus
  | FatArrow
  | ThinArrow
  | Other of char
  | Eof

let tok_to_string = function
  | Ident s -> Printf.sprintf "ident(%s)" s
  | Str s -> Printf.sprintf "%S" s
  | Int n -> string_of_int n
  | LBrace -> "{"
  | RBrace -> "}"
  | LParen -> "("
  | RParen -> ")"
  | LBracket -> "["
  | RBracket -> "]"
  | Colon2 -> "::"
  | Colon -> ":"
  | Semi -> ";"
  | Comma -> ","
  | Dot2 -> ".."
  | Dot -> "."
  | Eq2 -> "=="
  | Neq -> "!="
  | Eq -> "="
  | Lt -> "<"
  | Lte -> "<="
  | Gt -> ">"
  | Gte -> ">="
  | And2 -> "&&"
  | Amp -> "&"
  | Or2 -> "||"
  | Bang -> "!"
  | Plus -> "+"
  | Minus -> "-"
  | FatArrow -> "=>"
  | ThinArrow -> "->"
  | Other c -> Printf.sprintf "%C" c
  | Eof -> "<eof>"

let find_step_start src =
  (* Specs with pure fns delegate pub fn step -> fn step_checked *)
  match Lex.find src "fn step_checked(" with
  | Some i -> Some i
  | None -> Lex.find src "pub fn step("

let is_ident_start = function 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false
let is_ident_char = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false

let read_string src i =
  match Lex.read_string src i with Some r -> r | None -> Lex.fail "unterminated string literal"

(* A decimal literal with optional underscores and an integer suffix like [i64] *)
let read_int src i =
  let raw, next = Lex.span src i (fun c -> Lex.is_digit c || c = '_') in
  let clean = String.concat "" (String.split_on_char '_' raw) in
  let next =
    if next < String.length src && (src.[next] = 'i' || src.[next] = 'u') then
      snd (Lex.span src next is_ident_char)
    else next
  in
  match int_of_string_opt clean with
  | Some n -> (n, next)
  | None -> Lex.fail "integer literal out of OCaml int range: %s" raw

(* An identifier, or the name of a raw identifier [r#type] *)
let read_ident src i =
  let id, next = Lex.span src i is_ident_char in
  if id = "r" && next < String.length src && src.[next] = '#' then
    Lex.span src (next + 1) is_ident_char
  else (id, next)

let punct =
  Lex.punctuation
    [
      ("{", LBrace);
      ("}", RBrace);
      ("(", LParen);
      (")", RParen);
      ("[", LBracket);
      ("]", RBracket);
      (";", Semi);
      (",", Comma);
      ("+", Plus);
      ("::", Colon2);
      (":", Colon);
      ("..", Dot2);
      (".", Dot);
      ("->", ThinArrow);
      ("-", Minus);
      ("==", Eq2);
      ("=>", FatArrow);
      ("=", Eq);
      ("!=", Neq);
      ("!", Bang);
      ("<=", Lte);
      ("<", Lt);
      (">=", Gte);
      (">", Gt);
      ("&&", And2);
      ("&", Amp);
      ("||", Or2);
    ]

let tokenize src start =
  let scan i =
    let c = src.[i] in
    let next_is d = i + 1 < String.length src && src.[i + 1] = d in
    if Lex.is_space c then Lex.Skip (i + 1)
    else if c = '/' && next_is '/' then Lex.Skip (Lex.skip_line_comment src (i + 2))
    else if c = '/' && next_is '*' then Lex.Skip (Lex.skip_block_comment src (i + 2))
    else
      match Lex.match_punct punct src i with
      | Some (tok, next) -> Lex.Token (tok, next)
      | None ->
          if c = '"' then
            let s, next = read_string src (i + 1) in
            Lex.Token (Str s, next)
          else if Lex.is_digit c then
            let n, next = read_int src i in
            Lex.Token (Int n, next)
          else if is_ident_start c then
            let id, next = read_ident src i in
            Lex.Token (Ident id, next)
          else Lex.Token (Other c, i + 1)
  in
  Lex.tokenize ~eof:Eof src start scan

module C = Cursor.Make (struct
  type t = tok

  let eof = Eof
  let to_string = tok_to_string
  let ident = function Ident s -> Some s | _ -> None
  let str = function Str s -> Some s | _ -> None
end)

open C

(* Skip to the closing brace of the block whose opening brace is already consumed *)
let skip_block c =
  let depth = ref 1 in
  while !depth > 0 && cur c <> Eof do
    (match cur c with LBrace -> incr depth | RBrace -> decr depth | _ -> ());
    next c
  done

(* [state.status], [state.clone()] or [state.field]; [state] is consumed *)
let parse_state_access c =
  expect c Dot;
  let f = expect_ident c in
  if f = "status" then (
    if cur c = LParen then (
      next c;
      expect c RParen);
    StateTag)
  else if f = "clone" then (
    expect c LParen;
    expect c RParen;
    NextStateRef)
  else StateField f

(* Rust payload field projection: match &state.payload { ... => field.clone(), _ => unreachable!(...) }
   [match] is consumed *)
let parse_payload_projection c =
  if cur c = Amp then next c;
  expect_kw c "state";
  expect c Dot;
  expect_kw c "payload";
  expect c LBrace;
  while cur c <> FatArrow && cur c <> Eof do
    next c
  done;
  expect c FatArrow;
  let field = expect_ident c in
  skip_block c;
  StateField field

(* --- Expression parser --- *)

let rec parse_expr ~params c = parse_or ~params c

and parse_or ~params c =
  let rec loop lhs =
    if cur c = Or2 then (
      next c;
      loop (BinOp (Or, lhs, parse_and ~params c)))
    else lhs
  in
  loop (parse_and ~params c)

and parse_and ~params c =
  let rec loop lhs =
    if cur c = And2 then (
      next c;
      loop (BinOp (And, lhs, parse_eq ~params c)))
    else lhs
  in
  loop (parse_eq ~params c)

and parse_eq ~params c =
  let rec loop lhs =
    match cur c with
    | Eq2 ->
        next c;
        loop (BinOp (Eq, lhs, parse_rel ~params c))
    | Neq ->
        next c;
        loop (BinOp (Neq, lhs, parse_rel ~params c))
    | _ -> lhs
  in
  loop (parse_rel ~params c)

and parse_rel ~params c =
  let rec loop lhs =
    match cur c with
    | Lt ->
        next c;
        loop (BinOp (Lt, lhs, parse_add ~params c))
    | Lte ->
        next c;
        loop (BinOp (Lte, lhs, parse_add ~params c))
    | Gt ->
        next c;
        loop (BinOp (Gt, lhs, parse_add ~params c))
    | Gte ->
        next c;
        loop (BinOp (Gte, lhs, parse_add ~params c))
    | _ -> lhs
  in
  loop (parse_add ~params c)

and parse_add ~params c =
  let rec loop lhs =
    match cur c with
    | Plus ->
        next c;
        loop (BinOp (Add, lhs, parse_unary ~params c))
    | Minus ->
        next c;
        loop (BinOp (Sub, lhs, parse_unary ~params c))
    | _ -> lhs
  in
  loop (parse_unary ~params c)

and parse_unary ~params c =
  match cur c with
  | Bang ->
      next c;
      Not (parse_unary ~params c)
  | Amp ->
      next c;
      parse_unary ~params c
  | Minus -> (
      next c;
      match parse_unary ~params c with
      | IntLit n -> IntLit (-n)
      | ( StateTag | StateField _ | EventParam _ | ConfigVar _ | BoolLit _ | StringLit _ | Index _
        | MapUpdate _ | SetIncludes _ | SetAdd _ | SetRemove _ | PureCall _ | Not _ | BinOp _
        | NextStateRef ) as e ->
          BinOp (Sub, IntLit 0, e))
  | _ -> parse_postfix ~params c

and parse_args ~params c =
  expect c LParen;
  if cur c = RParen then (
    next c;
    [])
  else
    let rec loop acc =
      let a = parse_expr ~params c in
      let acc = a :: acc in
      if cur c = Comma then (
        next c;
        if cur c = RParen then (
          next c;
          List.rev acc)
        else loop acc)
      else (
        expect c RParen;
        List.rev acc)
    in
    loop []

and parse_postfix ~params c =
  let rec loop lhs =
    match cur c with
    | LBracket ->
        next c;
        let idx = parse_expr ~params c in
        expect c RBracket;
        loop (Index (lhs, idx))
    | Dot -> (
        next c;
        let m = expect_ident c in
        match m with
        | "clone" | "as_str" | "to_string" | "into" | "unwrap" | "copied" | "as_ref" ->
            expect c LParen;
            expect c RParen;
            loop lhs
        | "expect" ->
            ignore (parse_args ~params c);
            loop lhs
        | "get" -> (
            let args = parse_args ~params c in
            match args with
            | [] -> loop lhs (* NamedType.get() *)
            | [ k ] -> loop (Index (lhs, k)) (* BTreeMap.get(&k) *)
            | _ -> Lex.fail "unexpected .get() arity")
        | "contains" | "contains_key" -> (
            match parse_args ~params c with
            | [ elem ] -> loop (SetIncludes (lhs, elem))
            | _ -> Lex.fail "unexpected .%s() arity" m)
        | "put" -> (
            match parse_args ~params c with
            | [ k; v ] -> loop (MapUpdate (lhs, k, v))
            | _ -> Lex.fail "unexpected .put() arity")
        | other -> Lex.fail "unsupported Rust method .%s in generated step()" other)
    | _ -> lhs
  in
  loop (parse_atom ~params c)

and parse_atom ~params c =
  match cur c with
  | Int n ->
      next c;
      IntLit n
  | Str s ->
      next c;
      StringLit s
  | Ident "true" ->
      next c;
      BoolLit true
  | Ident "false" ->
      next c;
      BoolLit false
  | Ident "next_state" ->
      next c;
      NextStateRef
  | Ident "state" ->
      next c;
      parse_state_access c
  | Ident "match" ->
      next c;
      parse_payload_projection c
  | LBrace -> parse_collection_block ~params c
  | Ident "config" ->
      next c;
      expect c Dot;
      ConfigVar (expect_ident c)
  | Ident "fns" ->
      next c;
      expect c Dot;
      let fn_name = expect_ident c in
      let args = parse_args ~params c in
      PureCall (fn_name, args)
  | Ident
      (( "int_add" | "int_sub" | "int_mul" | "int_div" | "int_mod" | "set_add" | "set_remove"
       | "map_put" ) as name) ->
      next c;
      parse_builtin_call ~params c name
  | Ident "String" -> (
      next c;
      expect c Colon2;
      expect_kw c "from";
      match parse_args ~params c with [ e ] -> e | _ -> Lex.fail "String::from expects 1 arg")
  | Ident name ->
      next c;
      if cur c = Colon2 then (
        next c;
        let variant = expect_ident c in
        if cur c = LParen then
          (* Named/range wrapper: Attempts::new(e) or Attempts::try_from(e) *)
          match parse_args ~params c with
          | [ inner ] -> inner
          | _ -> Lex.fail "unexpected %s::%s(...) arity" name variant
        else StringLit variant)
      else if List.mem name params then EventParam name
      else Lex.fail "unexpected identifier %S in generated Rust step()" name
  | LParen ->
      next c;
      let e = parse_expr ~params c in
      expect c RParen;
      e
  | got -> Lex.fail "unexpected token %s in Rust expression" (tok_to_string got)

(* A collection update block:
   { let mut __s = base; let __v = elem; if !__s.contains(&__v) { __s.push(__v); } __s }
   { let mut __s = base; __s.retain(|__x| __x != &elem); __s }
   { let mut __m = base; __m.insert(k, v); __m }
   The opening brace is not yet consumed. *)
and parse_collection_block ~params c =
  next c;
  expect_kw c "let";
  expect_kw c "mut";
  ignore (expect_ident c);
  expect c Eq;
  let base = parse_expr ~params c in
  expect c Semi;
  let result =
    match cur c with
    | Ident "let" ->
        next c;
        ignore (expect_ident c);
        expect c Eq;
        let elem = parse_expr ~params c in
        expect c Semi;
        SetAdd (base, elem)
    | Ident _ -> (
        next c;
        expect c Dot;
        let op = expect_ident c in
        match op with
        | "insert" -> (
            match parse_args ~params c with
            | [ k; v ] -> MapUpdate (base, k, v)
            | _ -> Lex.fail "expected 2 args in .insert()")
        | "retain" ->
            expect c LParen;
            while cur c <> Neq && cur c <> Eof do
              next c
            done;
            expect c Neq;
            let elem = parse_expr ~params c in
            expect c RParen;
            SetRemove (base, elem)
        | other -> Lex.fail "unsupported collection block op .%s" other)
    | got -> Lex.fail "unexpected token %s in Rust block expression" (tok_to_string got)
  in
  skip_block c;
  result

(* A call of one of the generated arithmetic and collection helpers; the name is consumed *)
and parse_builtin_call ~params c name =
  match (name, parse_args ~params c) with
  | "int_add", [ a; b ] -> BinOp (Add, a, b)
  | "int_sub", [ a; b ] -> BinOp (Sub, a, b)
  | "int_mul", [ a; b ] -> BinOp (Mul, a, b)
  | "int_div", [ a; b ] -> BinOp (Div, a, b)
  | "int_mod", [ a; b ] -> BinOp (Mod, a, b)
  | "set_add", [ s; x ] -> SetAdd (s, x)
  | "set_remove", [ s; x ] -> SetRemove (s, x)
  | "map_put", [ m; k; v ] -> MapUpdate (m, k, v)
  | _ -> Lex.fail "%s expects %d args" name (if name = "map_put" then 3 else 2)

(* --- Statement / block parser --- *)

(* Names bound by the patterns of a payload [match], up to its first fat arrow *)
let rec bound_names c bound =
  match cur c with
  | FatArrow | Eof -> bound
  | LBrace ->
      next c;
      let bound = names_in_braces c bound in
      if cur c = RBrace then next c;
      bound_names c bound
  | _ ->
      next c;
      bound_names c bound

and names_in_braces c bound =
  match cur c with
  | RBrace | Eof -> bound
  | Ident b ->
      next c;
      names_in_braces c (b :: bound)
  | _ ->
      next c;
      names_in_braces c bound

(* The [k: v, ...] fields of a payload struct, if one follows. A field bound by the enclosing
   pattern is carried over as [k.clone()] and yields no update. *)
let parse_payload_fields ~params ~bound c =
  let rec fields () =
    if cur c = RBrace then []
    else
      let pk = expect_ident c in
      let update =
        if cur c = Colon then (
          next c;
          if List.mem pk bound then (
            ignore (expect_ident c);
            if cur c = Dot then (
              next c;
              ignore (expect_ident c);
              skip_balanced c LParen RParen);
            None)
          else Some (pk, parse_expr ~params c))
        else if List.mem pk bound then None
        else if List.mem pk params then Some (pk, EventParam pk)
        else Some (pk, StateField pk)
      in
      if cur c = Comma then next c;
      Option.to_list update @ fields ()
  in
  if cur c = LBrace then (
    next c;
    let updates = fields () in
    expect c RBrace;
    updates)
  else []

(* State-group stay update, from just after [match]:
   payload: match &state.payload {
       P::S1 { k, .. } => P::S1 { updated: expr, k: k.clone() },
       ...
   }
   Only the first arm's right-hand side is read. *)
let parse_stay_payload ~params c =
  while cur c <> LBrace && cur c <> Eof do
    next c
  done;
  expect c LBrace;
  let bound = bound_names c [] in
  expect c FatArrow;
  ignore (expect_ident c);
  expect c Colon2;
  ignore (expect_ident c);
  let updates = parse_payload_fields ~params ~bound c in
  let rec skip_to_close depth =
    if depth > 0 && cur c <> Eof then (
      let tok = cur c in
      next c;
      skip_to_close (match tok with LBrace -> depth + 1 | RBrace -> depth - 1 | _ -> depth))
  in
  skip_to_close 1;
  updates

(* After the [payload] key: the target state and updates the entry contributes *)
let parse_payload_entry ~params c target =
  expect c Colon;
  let target, updates =
    if cur c = Ident "match" then (
      next c;
      (target, parse_stay_payload ~params c))
    else (
      ignore (expect_ident c);
      expect c Colon2;
      let st = expect_ident c in
      (Some st, parse_payload_fields ~params ~bound:[] c))
  in
  if cur c = Comma then next c;
  (target, updates)

(* After any other key: a [status] entry sets the target state, the rest are field updates *)
let parse_field_entry ~params c key target =
  let value =
    if cur c = Colon then (
      next c;
      parse_expr ~params c)
    else if List.mem key params then EventParam key
    else StateField key
  in
  let target, updates =
    if key = "status" then
      match value with
      | StringLit st -> (Some st, [])
      | StateTag -> (target, [])
      | StateField _ | EventParam _ | ConfigVar _ | IntLit _ | BoolLit _ | Index _ | MapUpdate _
      | SetIncludes _ | SetAdd _ | SetRemove _ | PureCall _ | Not _ | BinOp _ | NextStateRef ->
          Lex.fail "unexpected status expression in next_state"
    else (target, [ (key, value) ])
  in
  if cur c = Comma then next c;
  (target, updates)

(* The functional-update tail [..state.clone()] *)
let parse_spread c =
  next c;
  expect_kw c "state";
  expect c Dot;
  expect_kw c "clone";
  expect c LParen;
  expect c RParen;
  if cur c = Comma then next c

let parse_next_state ~params c =
  expect_kw c "let";
  expect_kw c "next_state";
  expect c Eq;
  ignore (expect_ident c);
  let variant_target =
    if cur c = Colon2 then (
      next c;
      Some (expect_ident c))
    else None
  in
  expect c LBrace;
  let rec entries ~spread target updates =
    if cur c = RBrace then (spread, target, List.rev updates)
    else
      match cur c with
      | Dot2 ->
          parse_spread c;
          entries ~spread:true target updates
      | Ident key ->
          next c;
          let target, added =
            if key = "payload" then parse_payload_entry ~params c target
            else parse_field_entry ~params c key target
          in
          entries ~spread target (List.rev_append added updates)
      | got -> Lex.fail "unexpected token %s in next_state struct" (tok_to_string got)
  in
  let result = entries ~spread:false variant_target [] in
  expect c RBrace;
  expect c Semi;
  result

let parse_command ~params c =
  ignore (expect_ident c);
  expect c Colon2;
  let cmd_tag = expect_ident c in
  let cmd_fields =
    match cur c with
    | LParen ->
        let args = parse_args ~params c in
        List.mapi
          (fun idx a ->
            if idx = 0 && a = NextStateRef then ("state", a) else (Printf.sprintf "arg%d" idx, a))
          args
    | LBrace ->
        next c;
        let acc = ref [] in
        while cur c <> RBrace do
          let k = expect_ident c in
          let v =
            if cur c = Colon then (
              next c;
              parse_expr ~params c)
            else EventParam k
          in
          acc := (k, v) :: !acc;
          if cur c = Comma then next c
        done;
        expect c RBrace;
        List.rev !acc
    | _ -> []
  in
  { cmd_tag; cmd_fields }

let parse_commands_stmt ~params c =
  expect_kw c "let";
  expect_kw c "commands";
  expect c Eq;
  let cmds =
    match cur c with
    | Ident "Vec" ->
        next c;
        expect c Colon2;
        expect_kw c "new";
        expect c LParen;
        expect c RParen;
        []
    | Ident "vec" ->
        next c;
        expect c Bang;
        expect c LBracket;
        let acc = ref [] in
        while cur c <> RBracket do
          acc := parse_command ~params c :: !acc;
          if cur c = Comma then next c
        done;
        expect c RBracket;
        List.rev !acc
    | got -> Lex.fail "expected Vec::new() or vec![...], got %s" (tok_to_string got)
  in
  expect c Semi;
  cmds

let parse_outcome_return ~params c ~next_state_info ~commands =
  expect_kw c "return";
  ignore (expect_ident c);
  expect c Colon2;
  let kind = expect_ident c in
  expect c LBrace;
  let rule = ref None in
  let reason = ref "" in
  while cur c <> RBrace do
    let k = expect_ident c in
    (match k with
    | "rule" ->
        expect c Colon;
        rule := Some (expect_str c)
    | "reason" ->
        expect c Colon;
        reason := expect_str c
    | "state" | "commands" ->
        if cur c = Colon then (
          next c;
          ignore (parse_expr ~params c))
    | other -> Lex.fail "unexpected Rust outcome field %S" other);
    if cur c = Comma then next c
  done;
  expect c RBrace;
  expect c Semi;
  match (kind, !rule, next_state_info) with
  | "Transitioned", Some rule, Some (spread_state, target_state, updates) ->
      Transitioned { rule; spread_state; target_state; updates; commands }
  | "Rejected", Some rule, None -> Rejected { rule; reason = !reason }
  | "Ignored", Some rule, None -> Ignored { rule; reason = !reason }
  | _ -> Lex.fail "invalid Rust outcome %S" kind

let parse_branch ~params c =
  expect_kw c "if";
  let guard = parse_expr ~params c in
  expect c LBrace;
  let next_state_info, commands =
    if cur c = Ident "let" then
      let ns = parse_next_state ~params c in
      let cmds = parse_commands_stmt ~params c in
      (Some ns, cmds)
    else (None, [])
  in
  let outcome = parse_outcome_return ~params c ~next_state_info ~commands in
  expect c RBrace;
  { guard; outcome }

let parse_unhandled c =
  ignore (expect_ident c);
  expect c Colon2;
  expect_kw c "Unhandled";
  skip_balanced c LBrace RBrace;
  if cur c = Semi then next c

let find_fn_start src name =
  let needle = "fn " ^ name ^ "(" in
  let nlen = String.length needle in
  let slen = String.length src in
  let rec scan i =
    if i + nlen > slen then None
    else if String.sub src i nlen = needle && (i = 0 || src.[i - 1] = '\n' || src.[i - 1] = ' ')
    then Some i
    else scan (i + 1)
  in
  scan 0

let parse_branches ~params c =
  let branches = ref [] in
  while cur c = Ident "if" do
    branches := parse_branch ~params c :: !branches
  done;
  parse_unhandled c;
  expect c RBrace;
  List.rev !branches

let parse_handler src name ~params =
  match find_fn_start src name with
  | None -> Lex.fail "no handler function %S in Rust source" name
  | Some start ->
      let toks = tokenize src start in
      let c = of_tokens toks in
      expect_kw c "fn";
      expect_kw c name;
      skip_balanced c LParen RParen;
      if cur c = ThinArrow then (
        next c;
        while cur c <> LBrace && cur c <> Eof do
          next c
        done);
      expect c LBrace;
      parse_branches ~params c

let parse_arm src c =
  ignore (expect_ident c);
  expect c Colon2;
  let event = expect_ident c in
  let params =
    if cur c = LBrace then (
      next c;
      let acc = ref [] in
      while cur c <> RBrace do
        let p = expect_ident c in
        if cur c = Colon then (
          next c;
          ignore (expect_ident c));
        acc := p :: !acc;
        if cur c = Comma then next c
      done;
      expect c RBrace;
      List.rev !acc)
    else []
  in
  expect c FatArrow;
  let branches =
    match cur c with
    | LBrace ->
        next c;
        let bs =
          match cur c with
          | Ident handler when handler <> "if" && peek c 1 = LParen ->
              next c;
              skip_balanced c LParen RParen;
              if cur c = Semi then next c;
              expect c RBrace;
              parse_handler src handler ~params
          | _ -> parse_branches ~params c
        in
        if cur c = Comma then next c;
        bs
    | Ident handler ->
        next c;
        skip_balanced c LParen RParen;
        if cur c = Comma then next c;
        parse_handler src handler ~params
    | got -> Lex.fail "expected Rust match arm body, got %s" (tok_to_string got)
  in
  { event; branches }

let parse_step src =
  match find_step_start src with
  | None -> Error "no `pub fn step(` found in Rust source"
  | Some start -> (
      try
        let toks = tokenize src start in
        let c = of_tokens toks in
        if cur c = Ident "pub" then next c;
        expect_kw c "fn";
        ignore (expect_ident c);
        skip_balanced c LParen RParen;
        if cur c = ThinArrow then (
          next c;
          while cur c <> LBrace && cur c <> Eof do
            next c
          done);
        expect c LBrace;
        let ir =
          match cur c with
          | Ident "match" ->
              next c;
              expect_kw c "event";
              expect c LBrace;
              let cases = ref [] in
              while cur c <> RBrace && cur c <> Eof do
                cases := parse_arm src c :: !cases
              done;
              expect c RBrace;
              { cases = List.rev !cases }
          | _ ->
              parse_unhandled c;
              { cases = [] }
        in
        Ok ir
      with Lex.Parse_error msg -> Error msg)
