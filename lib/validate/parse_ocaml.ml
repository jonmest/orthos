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
  | ColonGt
  | Colon2
  | Colon
  | Comma
  | Semi
  | Dot
  | Eq
  | Neq
  | Lt
  | Lte
  | Gt
  | Gte
  | And2
  | Or2
  | Pipe
  | Arrow
  | PlusBang
  | MinusBang
  | StarBang
  | SlashBang
  | PercentBang
  | Plus
  | Minus
  | Tilde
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
  | ColonGt -> ":>"
  | Colon2 -> "::"
  | Colon -> ":"
  | Comma -> ","
  | Semi -> ";"
  | Dot -> "."
  | Eq -> "="
  | Neq -> "<>"
  | Lt -> "<"
  | Lte -> "<="
  | Gt -> ">"
  | Gte -> ">="
  | And2 -> "&&"
  | Or2 -> "||"
  | Pipe -> "|"
  | Arrow -> "->"
  | PlusBang -> "+!"
  | MinusBang -> "-!"
  | StarBang -> "*!"
  | SlashBang -> "/!"
  | PercentBang -> "%!"
  | Plus -> "+"
  | Minus -> "-"
  | Tilde -> "~"
  | Other c -> Printf.sprintf "%C" c
  | Eof -> "<eof>"

let find_step_start src = Lex.find src "let step ("

(* [i] is just after the opening ["(*"]; returns the position after the matching close *)
let skip_comment src i =
  let len = String.length src in
  let i = ref i and depth = ref 1 in
  while !i + 1 < len && !depth > 0 do
    if src.[!i] = '(' && src.[!i + 1] = '*' then (
      incr depth;
      i := !i + 2)
    else if src.[!i] = '*' && src.[!i + 1] = ')' then (
      decr depth;
      i := !i + 2)
    else incr i
  done;
  !i

let is_ident_start = function 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false

let is_ident_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true
  | _ -> false

let read_string src i =
  match Lex.read_string src i with Some r -> r | None -> Lex.fail "unterminated string literal"

let read_int src i =
  let raw, next = Lex.span src i (fun c -> Lex.is_digit c || c = '_') in
  let clean = String.concat "" (String.split_on_char '_' raw) in
  match int_of_string_opt clean with
  | Some n -> (n, next)
  | None -> Lex.fail "integer literal out of OCaml int range: %s" raw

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
      (".", Dot);
      ("~", Tilde);
      (",", Comma);
      ("::", Colon2);
      (":>", ColonGt);
      (":", Colon);
      ("=", Eq);
      ("<>", Neq);
      ("<=", Lte);
      ("<", Lt);
      (">=", Gte);
      (">", Gt);
      ("&&", And2);
      ("||", Or2);
      ("|", Pipe);
      ("+!", PlusBang);
      ("+", Plus);
      ("->", Arrow);
      ("-!", MinusBang);
      ("-", Minus);
      ("*!", StarBang);
      ("/!", SlashBang);
      ("%!", PercentBang);
    ]

let tokenize src start =
  let scan i =
    let c = src.[i] in
    if Lex.is_space c then Lex.Skip (i + 1)
    else if c = '(' && i + 1 < String.length src && src.[i + 1] = '*' then
      Lex.Skip (skip_comment src (i + 2))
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
            let id, next = Lex.span src i is_ident_char in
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

let is_upper_ident s = String.length s > 0 && s.[0] >= 'A' && s.[0] <= 'Z'

let skip_type_until c stops =
  let depth = ref 0 in
  let stop () = !depth = 0 && List.mem (cur c) stops in
  while not (stop ()) do
    match cur c with
    | Eof -> Lex.fail "unexpected EOF in OCaml type annotation"
    | LParen | LBrace | LBracket ->
        incr depth;
        next c
    | RParen | RBrace | RBracket ->
        if !depth > 0 then decr depth;
        next c
    | _ -> next c
  done

(* --- Expression parser --- *)

(* The remaining arms of a [match] expression, up to its closing paren *)
let skip_match_arms c =
  let rec go depth =
    match cur c with
    | Eof -> ()
    | RParen when depth = 0 -> ()
    | tok ->
        next c;
        go
          (match tok with
          | LParen | LBrace | LBracket -> depth + 1
          | RParen | RBrace | RBracket -> max 0 (depth - 1)
          | _ -> depth)
  in
  go 0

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
      loop (BinOp (And, lhs, parse_cmp ~params c)))
    else lhs
  in
  loop (parse_cmp ~params c)

and parse_cmp ~params c =
  let rec loop lhs =
    match cur c with
    | Eq ->
        next c;
        loop (BinOp (Eq, lhs, parse_add ~params c))
    | Neq ->
        next c;
        loop (BinOp (Neq, lhs, parse_add ~params c))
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
    | Plus | PlusBang ->
        next c;
        loop (BinOp (Add, lhs, parse_mul ~params c))
    | Minus | MinusBang ->
        next c;
        loop (BinOp (Sub, lhs, parse_mul ~params c))
    | _ -> lhs
  in
  loop (parse_mul ~params c)

and parse_mul ~params c =
  let rec loop lhs =
    match cur c with
    | StarBang ->
        next c;
        loop (BinOp (Mul, lhs, parse_app ~params c))
    | SlashBang ->
        next c;
        loop (BinOp (Div, lhs, parse_app ~params c))
    | PercentBang ->
        next c;
        loop (BinOp (Mod, lhs, parse_app ~params c))
    | _ -> lhs
  in
  loop (parse_app ~params c)

and parse_app ~params c =
  match cur c with
  | Ident "not" ->
      next c;
      Not (parse_atom ~params c)
  | Ident "status" ->
      next c;
      expect_kw c "state";
      StateTag
  | Ident "if" ->
      next c;
      parse_set_add_if ~params c
  | Ident "match" ->
      next c;
      parse_match ~params c
  | Minus -> (
      next c;
      match parse_atom ~params c with
      | IntLit n -> IntLit (-n)
      | ( StateTag | StateField _ | EventParam _ | ConfigVar _ | BoolLit _ | StringLit _ | Index _
        | MapUpdate _ | SetIncludes _ | SetAdd _ | SetRemove _ | PureCall _ | Not _ | BinOp _
        | NextStateRef ) as e ->
          BinOp (Sub, IntLit 0, e))
  | Ident s when String.starts_with ~prefix:"checked_" s ->
      next c;
      if s = "checked_ok" then parse_atom ~params c else parse_checked_call ~params c s
  | Ident m when is_upper_ident m ->
      next c;
      if cur c = Dot then (
        next c;
        parse_member_call ~params c m (expect_ident c))
      else StringLit m
  | _ -> parse_atom ~params c

(* Set add: if List.mem x s then s else x :: s *)
and parse_set_add_if ~params c =
  expect_kw c "List";
  expect c Dot;
  expect_kw c "mem";
  let elem = parse_atom ~params c in
  let base = parse_atom ~params c in
  expect_kw c "then";
  ignore (parse_expr ~params c);
  expect_kw c "else";
  ignore (parse_atom ~params c);
  expect c Colon2;
  ignore (parse_expr ~params c);
  SetAdd (base, elem)

and parse_match ~params c =
  let res =
    match cur c with
    | Ident "state" ->
        (* Payload field projection: match state.payload with ... -> field | ... *)
        next c;
        expect c Dot;
        expect_kw c "payload";
        expect_kw c "with";
        while cur c <> Arrow && cur c <> Eof do
          next c
        done;
        expect c Arrow;
        StateField (expect_ident c)
    | _ ->
        (* Range wrapper: match TypeName.of_int expr with Ok x -> x | Error ... *)
        parse_expr ~params c
  in
  skip_match_arms c;
  res

(* checked_<fn> fns ~p1:e1 ~p2:e2 *)
and parse_checked_call ~params c fn =
  if cur c = Ident "fns" then next c;
  PureCall (fn, parse_checked_args ~params c)

and parse_checked_args ~params c =
  if cur c = Tilde then (
    next c;
    ignore (expect_ident c);
    expect c Colon;
    let arg = parse_atom ~params c in
    arg :: parse_checked_args ~params c)
  else []

(* [m.member args] for a module [m] (List, a Set or Map module, a range type) *)
and parse_member_call ~params c m member =
  match member with
  | "put" ->
      let map = parse_atom ~params c in
      let k = parse_atom ~params c in
      let v = parse_atom ~params c in
      MapUpdate (map, k, v)
  | "get" ->
      let map = parse_atom ~params c in
      let k = parse_atom ~params c in
      Index (map, k)
  | "find" | "assoc" ->
      let k = parse_atom ~params c in
      let map = parse_atom ~params c in
      Index (map, k)
  | "mem" | "mem_assoc" ->
      let k = parse_atom ~params c in
      let coll = parse_atom ~params c in
      SetIncludes (coll, k)
  | "filter" ->
      (* List.filter (fun __x -> __x <> elem) set *)
      expect c LParen;
      expect_kw c "fun";
      ignore (expect_ident c);
      expect c Arrow;
      ignore (expect_ident c);
      expect c Neq;
      let elem = parse_expr ~params c in
      expect c RParen;
      let base = parse_atom ~params c in
      SetRemove (base, elem)
  | "add" ->
      let a1 = parse_atom ~params c in
      let a2 = parse_atom ~params c in
      (* StringSet.add x s (2 args) vs StringMap.add k v m (3 args) *)
      if String.ends_with ~suffix:"Map" m then
        let m_expr = parse_atom ~params c in
        MapUpdate (m_expr, a1, a2)
      else SetAdd (a2, a1)
  | "remove" ->
      let x = parse_atom ~params c in
      let s_expr = parse_atom ~params c in
      SetRemove (s_expr, x)
  | "of_int" | "of_int_exn" | "of_string" | "of_string_exn" | "of_val" -> parse_atom ~params c
  | v when is_upper_ident v -> StringLit v
  | other -> Lex.fail "unsupported OCaml %s.%s in generated step()" m other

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
      expect c Dot;
      let f = expect_ident c in
      if f = "status" then StateTag else StateField f
  | Ident "config" ->
      next c;
      expect c Dot;
      ConfigVar (expect_ident c)
  | Ident m when is_upper_ident m ->
      next c;
      if cur c = Dot then (
        next c;
        let v = expect_ident c in
        StringLit v)
      else StringLit m
  | Ident name when List.mem name params ->
      next c;
      EventParam name
  | LParen ->
      next c;
      let e = parse_expr ~params c in
      if cur c = Comma then (
        (* Map put: ((k, v) :: List.remove_assoc k map) *)
        next c;
        let v = parse_expr ~params c in
        expect c RParen;
        expect c Colon2;
        expect_kw c "List";
        expect c Dot;
        expect_kw c "remove_assoc";
        ignore (parse_atom ~params c);
        let map = parse_atom ~params c in
        MapUpdate (map, e, v))
      else (
        (* Optional OCaml type annotation / coercion: (e : T :> U) or (e : T) *)
        (match cur c with
        | Colon | ColonGt -> skip_type_until c [ RParen ]
        | _ -> ());
        expect c RParen;
        e)
  | got -> Lex.fail "unexpected token %s in OCaml expression" (tok_to_string got)

(* --- Statement / arm parser --- *)

(* Names bound by the patterns of a payload [match], up to its first arrow *)
let rec bound_names c bound =
  match cur c with
  | Arrow | Eof -> bound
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
  | Ident b when b <> "_" ->
      next c;
      names_in_braces c (b :: bound)
  | _ ->
      next c;
      names_in_braces c bound

(* The [k = v; ...] fields of a payload record, if one follows. A field bound by the enclosing
   pattern is carried over and yields no update. *)
let parse_payload_fields ~params ~bound c =
  let rec fields () =
    if cur c = RBrace then []
    else
      let pk = expect_ident c in
      let update =
        if cur c = Eq then (
          next c;
          if List.mem pk bound then (
            ignore (expect_ident c);
            None)
          else Some (pk, parse_expr ~params c))
        else if List.mem pk bound then None
        else if List.mem pk params then Some (pk, EventParam pk)
        else Some (pk, StateField pk)
      in
      if cur c = Semi then next c;
      Option.to_list update @ fields ()
  in
  if cur c = LBrace then (
    next c;
    let updates = fields () in
    expect c RBrace;
    updates)
  else []

(* State-group stay update:
   payload = (match state.payload with Payload.S1 { k; _ } -> Payload.S1 { ... } | ...) *)
let parse_stay_payload ~params c =
  next c;
  expect_kw c "match";
  while cur c <> Ident "with" && cur c <> Eof do
    next c
  done;
  expect_kw c "with";
  let bound = bound_names c [] in
  expect c Arrow;
  expect_kw c "Payload";
  expect c Dot;
  ignore (expect_ident c);
  let updates = parse_payload_fields ~params ~bound c in
  let rec skip_to_close depth =
    if depth > 0 && cur c <> Eof then (
      let tok = cur c in
      next c;
      skip_to_close (match tok with LParen -> depth + 1 | RParen -> depth - 1 | _ -> depth))
  in
  skip_to_close 1;
  updates

(* After the [payload] key: the target state and updates the entry contributes *)
let parse_payload_entry ~params c target =
  expect c Eq;
  let target, updates =
    if cur c = LParen then (target, parse_stay_payload ~params c)
    else (
      expect_kw c "Payload";
      expect c Dot;
      let st = expect_ident c in
      (Some st, parse_payload_fields ~params ~bound:[] c))
  in
  if cur c = Semi then next c;
  (target, updates)

(* After any other key: a [status] entry sets the target state, the rest are field updates *)
let parse_field_entry ~params c key target =
  let value =
    if cur c = Eq then (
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
          Lex.fail "unexpected status expression in OCaml next_state"
    else (target, [ (key, value) ])
  in
  if cur c = Semi then next c;
  (target, updates)

let parse_next_state ~params c =
  expect_kw c "let";
  expect_kw c "next_state";
  expect c Eq;
  expect c LBrace;
  let spread_state = cur c = Ident "state" in
  if spread_state then (
    next c;
    expect_kw c "with");
  let rec entries target updates =
    if cur c = RBrace then (target, List.rev updates)
    else
      let key = expect_ident c in
      let target, added =
        if key = "payload" then parse_payload_entry ~params c target
        else parse_field_entry ~params c key target
      in
      entries target (List.rev_append added updates)
  in
  let target_state, updates = entries None [] in
  expect c RBrace;
  expect_kw c "in";
  (spread_state, target_state, updates)

let parse_command ~params c =
  let cmd_tag = expect_ident c in
  let cmd_fields =
    match cur c with
    | Ident "next_state" ->
        next c;
        [ ("state", NextStateRef) ]
    | LBrace ->
        next c;
        let acc = ref [] in
        while cur c <> RBrace do
          let k = expect_ident c in
          let v =
            if cur c = Eq then (
              next c;
              parse_expr ~params c)
            else EventParam k
          in
          acc := (k, v) :: !acc;
          if cur c = Semi then next c
        done;
        expect c RBrace;
        List.rev !acc
    | _ -> []
  in
  { cmd_tag; cmd_fields }

let parse_commands_list ~params c =
  expect c LBracket;
  let acc = ref [] in
  while cur c <> RBracket do
    acc := parse_command ~params c :: !acc;
    if cur c = Semi then next c
  done;
  expect c RBracket;
  List.rev !acc

let parse_outcome_expr ~params c ~next_state_info =
  let kind = expect_ident c in
  expect c LBrace;
  let rule = ref None in
  let reason = ref "" in
  let commands = ref [] in
  while cur c <> RBrace do
    let k = expect_ident c in
    (match k with
    | "rule" ->
        expect c Eq;
        rule := Some (expect_str c)
    | "reason" ->
        expect c Eq;
        reason := expect_str c
    | "commands" ->
        expect c Eq;
        commands := parse_commands_list ~params c
    | "state" ->
        if cur c = Eq then (
          next c;
          ignore (expect_ident c))
    | other -> Lex.fail "unexpected OCaml outcome field %S" other);
    if cur c = Semi then next c
  done;
  expect c RBrace;
  match (kind, !rule, next_state_info) with
  | "Transitioned", Some rule, Some (spread_state, target_state, updates) ->
      Transitioned { rule; spread_state; target_state; updates; commands = !commands }
  | "Rejected", Some rule, None -> Rejected { rule; reason = !reason }
  | "Ignored", Some rule, None -> Ignored { rule; reason = !reason }
  | _ -> Lex.fail "invalid OCaml outcome %S" kind

let parse_if_chain ~params c =
  let rec loop acc =
    if cur c = Ident "if" then (
      next c;
      let guard = parse_expr ~params c in
      expect_kw c "then";
      let next_state_info =
        if cur c = Ident "let" then Some (parse_next_state ~params c) else None
      in
      let outcome = parse_outcome_expr ~params c ~next_state_info in
      expect_kw c "else";
      loop ({ guard; outcome } :: acc))
    else (
      (* Trailing: Unhandled { state } *)
      expect_kw c "Unhandled";
      expect c LBrace;
      expect_kw c "state";
      if cur c = Eq then (
        next c;
        expect_kw c "state");
      if cur c = Semi then next c;
      expect c RBrace;
      List.rev acc)
  in
  loop []

let parse_arm c =
  expect c Pipe;
  let event = expect_ident c in
  let params =
    if cur c = LBrace then (
      next c;
      let acc = ref [] in
      while cur c <> RBrace do
        let p = expect_ident c in
        if cur c = Eq then (
          next c;
          ignore (expect_ident c));
        acc := p :: !acc;
        if cur c = Semi then next c
      done;
      expect c RBrace;
      List.rev !acc)
    else []
  in
  expect c Arrow;
  let branches = parse_if_chain ~params c in
  { event; branches }

let parse_step src =
  match find_step_start src with
  | None -> Error "no `let step (` found in OCaml source"
  | Some start -> (
      try
        let toks = tokenize src start in
        let c = of_tokens toks in
        expect_kw c "let";
        expect_kw c "step";
        (* Skip typed parameters until `=` *)
        while cur c <> Eq && cur c <> Eof do
          next c
        done;
        expect c Eq;
        if cur c = Ident "try" then (
          next c;
          if cur c = LParen then next c);
        let ir =
          match cur c with
          | Ident "match" ->
              next c;
              expect_kw c "event";
              expect_kw c "with";
              let cases = ref [] in
              while cur c = Pipe do
                cases := parse_arm c :: !cases
              done;
              { cases = List.rev !cases }
          | Ident "Unhandled" ->
              expect_kw c "Unhandled";
              expect c LBrace;
              expect_kw c "state";
              expect c RBrace;
              { cases = [] }
          | got -> Lex.fail "expected `match event with` or `Unhandled`, got %s" (tok_to_string got)
        in
        Ok ir
      with Lex.Parse_error msg -> Error msg)
