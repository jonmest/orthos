open Core_ir

type tok =
  | Ident of string
  | Str of string
  | BigInt of int
  | LBrace
  | RBrace
  | LParen
  | RParen
  | LBracket
  | RBracket
  | Colon
  | Semi
  | Comma
  | Dot
  | Spread
  | Eq3
  | Neq2
  | Eq
  | Lt
  | Lte
  | Gt
  | Gte
  | And2
  | Or2
  | Bang
  | Plus
  | Minus
  | Star
  | Question
  | Arrow
  | Eof

let tok_to_string = function
  | Ident s -> Printf.sprintf "ident(%s)" s
  | Str s -> Printf.sprintf "%S" s
  | BigInt n -> Printf.sprintf "%dn" n
  | LBrace -> "{"
  | RBrace -> "}"
  | LParen -> "("
  | RParen -> ")"
  | LBracket -> "["
  | RBracket -> "]"
  | Colon -> ":"
  | Semi -> ";"
  | Comma -> ","
  | Dot -> "."
  | Spread -> "..."
  | Eq3 -> "==="
  | Neq2 -> "!=="
  | Eq -> "="
  | Lt -> "<"
  | Lte -> "<="
  | Gt -> ">"
  | Gte -> ">="
  | And2 -> "&&"
  | Or2 -> "||"
  | Bang -> "!"
  | Plus -> "+"
  | Minus -> "-"
  | Star -> "*"
  | Question -> "?"
  | Arrow -> "=>"
  | Eof -> "<eof>"

(* Find the start of [export function step(] in the TS source. *)
let find_step_start src = Lex.find src "export function step"
let is_ident_start = function 'a' .. 'z' | 'A' .. 'Z' | '_' | '$' -> true | _ -> false
let is_ident_char = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '$' -> true | _ -> false

let read_string src i =
  match Lex.read_string src i with Some r -> r | None -> Lex.fail "unterminated string literal"

(* A decimal literal with an optional [n] suffix *)
let read_bigint src i =
  let digits, next = Lex.span src i Lex.is_digit in
  let next = if next < String.length src && src.[next] = 'n' then next + 1 else next in
  match int_of_string_opt digits with
  | Some n -> (n, next)
  | None -> Lex.fail "integer literal out of OCaml int range: %s" digits

let punct =
  Lex.punctuation
    [
      ("[", LBracket);
      ("]", RBracket);
      (":", Colon);
      (";", Semi);
      (",", Comma);
      ("?", Question);
      ("+", Plus);
      ("-", Minus);
      ("*", Star);
      ("...", Spread);
      (".", Dot);
      ("===", Eq3);
      ("=>", Arrow);
      ("=", Eq);
      ("!==", Neq2);
      ("!", Bang);
      ("<=", Lte);
      ("<", Lt);
      (">=", Gte);
      (">", Gt);
      ("&&", And2);
      ("||", Or2);
    ]

(* Tokenize from [start] through the closing brace of [step(...)]. *)
let tokenize src start =
  let paren_depth = ref 0 in
  let brace_depth = ref 0 in
  let in_body = ref false in
  let scan i =
    let c = src.[i] in
    let next_is d = i + 1 < String.length src && src.[i + 1] = d in
    if Lex.is_space c then Lex.Skip (i + 1)
    else if c = '/' && next_is '/' then Lex.Skip (Lex.skip_line_comment src (i + 2))
    else if c = '/' && next_is '*' then Lex.Skip (Lex.skip_block_comment src (i + 2))
    else
      match c with
      | '{' ->
          if !in_body then incr brace_depth
          else if !paren_depth = 0 then (
            in_body := true;
            brace_depth := 1);
          Lex.Token (LBrace, i + 1)
      | '}' ->
          if !in_body then (
            decr brace_depth;
            if !brace_depth = 0 then Lex.Last RBrace else Lex.Token (RBrace, i + 1))
          else Lex.Token (RBrace, i + 1)
      | '(' ->
          incr paren_depth;
          Lex.Token (LParen, i + 1)
      | ')' ->
          if !paren_depth > 0 then decr paren_depth;
          Lex.Token (RParen, i + 1)
      | _ -> (
          match Lex.match_punct punct src i with
          | Some (tok, next) -> Lex.Token (tok, next)
          | None ->
              if c = '"' then
                let s, next = read_string src (i + 1) in
                Lex.Token (Str s, next)
              else if Lex.is_digit c then
                let n, next = read_bigint src i in
                Lex.Token (BigInt n, next)
              else if is_ident_start c then
                let id, next = Lex.span src i is_ident_char in
                Lex.Token (Ident id, next)
              else Lex.fail "unexpected character %C in generated step()" c)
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

(* Skip a TS type annotation until one of the stopping tokens (at depth 0). *)
let skip_type_until c stops =
  let depth = ref 0 in
  let stop () = !depth = 0 && List.mem (cur c) stops in
  while not (stop ()) do
    match cur c with
    | Eof -> Lex.fail "unexpected EOF in type annotation"
    | LParen | LBrace | LBracket | Lt ->
        incr depth;
        next c
    | RParen | RBrace | RBracket | Gt ->
        if !depth > 0 then decr depth;
        next c
    | _ -> next c
  done

(* A handler `step` routes to: [function __onEvent(]. *)
let find_function_start src name = Lex.find src ("function " ^ name ^ "(")

(* --- Expression parser --- *)

let rec parse_expr c = parse_ternary c

and parse_ternary c =
  let e = parse_or c in
  if cur c = Question then (
    next c;
    let t_branch = parse_expr c in
    expect c Colon;
    let f_branch = parse_expr c in
    (* Recognize set-add pattern: (set.includes(x) ? set : [...set, x]) *)
    match (e, t_branch, f_branch) with
    | SetIncludes (s1, elem), s2, SetAdd (s3, elem2) when s1 = s2 && s1 = s3 && elem = elem2 ->
        SetAdd (s1, elem)
    | ( ( StateTag | StateField _ | EventParam _ | ConfigVar _ | IntLit _ | BoolLit _ | StringLit _
        | Index _ | MapUpdate _ | SetIncludes _ | SetAdd _ | SetRemove _ | PureCall _ | Not _
        | BinOp _ | NextStateRef ),
        _,
        _ ) ->
        Lex.fail "unsupported ternary expression in generated step()")
  else e

and parse_or c =
  let rec loop lhs =
    if cur c = Or2 then (
      next c;
      loop (BinOp (Or, lhs, parse_and c)))
    else lhs
  in
  loop (parse_and c)

and parse_and c =
  let rec loop lhs =
    if cur c = And2 then (
      next c;
      loop (BinOp (And, lhs, parse_eq c)))
    else lhs
  in
  loop (parse_eq c)

and parse_eq c =
  let rec loop lhs =
    match cur c with
    | Eq3 ->
        next c;
        loop (BinOp (Eq, lhs, parse_rel c))
    | Neq2 ->
        next c;
        loop (BinOp (Neq, lhs, parse_rel c))
    | _ -> lhs
  in
  loop (parse_rel c)

and parse_rel c =
  let rec loop lhs =
    match cur c with
    | Lt ->
        next c;
        loop (BinOp (Lt, lhs, parse_add c))
    | Lte ->
        next c;
        loop (BinOp (Lte, lhs, parse_add c))
    | Gt ->
        next c;
        loop (BinOp (Gt, lhs, parse_add c))
    | Gte ->
        next c;
        loop (BinOp (Gte, lhs, parse_add c))
    | _ -> lhs
  in
  loop (parse_add c)

and parse_add c =
  let rec loop lhs =
    match cur c with
    | Plus ->
        next c;
        loop (BinOp (Add, lhs, parse_mul c))
    | Minus ->
        next c;
        loop (BinOp (Sub, lhs, parse_mul c))
    | _ -> lhs
  in
  loop (parse_mul c)

and parse_mul c =
  let rec loop lhs =
    match cur c with
    | Star ->
        next c;
        loop (BinOp (Mul, lhs, parse_unary c))
    | _ -> lhs
  in
  loop (parse_unary c)

and parse_unary c =
  match cur c with
  | Bang ->
      next c;
      Not (parse_unary c)
  | Minus -> (
      next c;
      match parse_unary c with
      | IntLit n -> IntLit (-n)
      | ( StateTag | StateField _ | EventParam _ | ConfigVar _ | BoolLit _ | StringLit _ | Index _
        | MapUpdate _ | SetIncludes _ | SetAdd _ | SetRemove _ | PureCall _ | Not _ | BinOp _
        | NextStateRef ) as e ->
          BinOp (Sub, IntLit 0, e))
  | _ -> parse_postfix c

and parse_postfix c =
  let rec loop lhs =
    match cur c with
    | LBracket ->
        next c;
        let idx = parse_expr c in
        expect c RBracket;
        loop (Index (lhs, idx))
    | Dot -> (
        next c;
        let member = expect_ident c in
        match member with
        | "includes" ->
            expect c LParen;
            let elem = parse_expr c in
            expect c RParen;
            loop (SetIncludes (lhs, elem))
        | "filter" ->
            (* set.filter((__x) => __x !== elem) *)
            expect c LParen;
            expect c LParen;
            let param = expect_ident c in
            expect c RParen;
            expect c Arrow;
            let v = expect_ident c in
            if v <> param then Lex.fail "unexpected filter lambda variable %s" v;
            expect c Neq2;
            let elem = parse_expr c in
            expect c RParen;
            loop (SetRemove (lhs, elem))
        | _ -> Lex.fail "unsupported member access .%s in generated step()" member)
    | _ -> lhs
  in
  loop (parse_atom c)

and parse_atom c =
  match cur c with
  | BigInt n ->
      next c;
      IntLit n
  | Str s ->
      next c;
      StringLit s
  | Ident name ->
      next c;
      parse_ident_atom c name
  | LParen ->
      next c;
      let e = parse_expr c in
      (* Optional TS cast: (expr as string) / (expr as Type) *)
      (match cur c with
      | Ident "as" ->
          next c;
          skip_type_until c [ RParen ]
      | _ -> ());
      expect c RParen;
      e
  | LBracket ->
      (* Array spread used in set-add: [...set, elem] *)
      next c;
      expect c Spread;
      let base = parse_expr c in
      expect c Comma;
      let elem = parse_expr c in
      expect c RBracket;
      SetAdd (base, elem)
  | LBrace ->
      (* Map update: { ...map, [k]: v } *)
      next c;
      expect c Spread;
      let base = parse_expr c in
      expect c Comma;
      expect c LBracket;
      let key = parse_expr c in
      expect c RBracket;
      expect c Colon;
      let value = parse_expr c in
      if cur c = Comma then next c;
      expect c RBrace;
      MapUpdate (base, key, value)
  | got -> Lex.fail "unexpected token %s in expression" (tok_to_string got)

(* An atom that starts with the identifier [name], already consumed *)
and parse_ident_atom c name =
  match name with
  | "true" -> BoolLit true
  | "false" -> BoolLit false
  | "nextState" -> NextStateRef
  | "statusOf" ->
      (* statusOf(state): the status, read without narrowing state *)
      expect c LParen;
      expect_kw c "state";
      expect c RParen;
      StateTag
  | "isState" ->
      (* isState(state, "S"): the payload-narrowing type guard *)
      expect c LParen;
      expect_kw c "state";
      expect c Comma;
      let s = expect_str c in
      expect c RParen;
      BinOp (Eq, StateTag, StringLit s)
  | "state" ->
      expect c Dot;
      let f = expect_ident c in
      if f = "tag" then StateTag else StateField f
  | "event" ->
      expect c Dot;
      EventParam (expect_ident c)
  | "config" ->
      expect c Dot;
      ConfigVar (expect_ident c)
  | "Object" ->
      (* Object.prototype.hasOwnProperty.call(map, key) *)
      expect c Dot;
      expect_kw c "prototype";
      expect c Dot;
      expect_kw c "hasOwnProperty";
      expect c Dot;
      expect_kw c "call";
      let m, k = parse_call_pair c in
      SetIncludes (m, k)
  | "intDiv" ->
      let a, b = parse_call_pair c in
      BinOp (Div, a, b)
  | "intMod" ->
      let a, b = parse_call_pair c in
      BinOp (Mod, a, b)
  | "deepEqual" ->
      let a, b = parse_call_pair c in
      BinOp (Eq, a, b)
  | "unwrapChecked" | "String" ->
      expect c LParen;
      let inner = parse_expr c in
      expect c RParen;
      inner
  | fn_name -> parse_named_call c fn_name

(* [(a, b)] *)
and parse_call_pair c =
  expect c LParen;
  let a = parse_expr c in
  expect c Comma;
  let b = parse_expr c in
  expect c RParen;
  (a, b)

(* After an identifier that is no keyword of the generated code: a type wrapper or a pure call *)
and parse_named_call c fn_name =
  if cur c = Dot then (
    (* Named/range type wrapper: TypeName.of(expr) or TypeName.unsafe(expr) *)
    next c;
    let m = expect_ident c in
    if m <> "of" && m <> "unsafe" then Lex.fail "unexpected %s.%s in generated step()" fn_name m;
    expect c LParen;
    let inner = parse_expr c in
    expect c RParen;
    inner)
  else if cur c = LParen then (
    next c;
    let args = parse_arg_list c in
    expect c RParen;
    (* Orthos emits checked<Fn>(fns, a1, a2, ...): strip leading fns arg. *)
    PureCall (fn_name, args))
  else Lex.fail "unexpected bare identifier %S in generated step()" fn_name

and parse_arg_list c =
  if cur c = RParen then []
  else
    let rec loop acc =
      (* Allow leading [fns] identifier in checked<Fn>(fns, ...) *)
      let arg =
        match cur c with
        | Ident "fns" ->
            next c;
            None
        | _ -> Some (parse_expr c)
      in
      let acc = match arg with Some a -> a :: acc | None -> acc in
      if cur c = Comma then (
        next c;
        loop acc)
      else List.rev acc
    in
    loop []

(* --- Statement / block parser --- *)

let parse_next_state_object c =
  let wrapped =
    match cur c with
    | Ident "makeState" ->
        next c;
        if cur c = Lt then skip_balanced c Lt Gt;
        expect c LParen;
        true
    | _ -> false
  in
  expect c LBrace;
  let spread_state = ref false in
  let target_state = ref None in
  let updates = ref [] in
  while cur c <> RBrace do
    match cur c with
    | Spread ->
        next c;
        expect_kw c "state";
        spread_state := true;
        if cur c = Comma then next c
    | Ident key ->
        next c;
        expect c Colon;
        if key = "tag" then target_state := Some (expect_str c)
        else updates := (key, parse_expr c) :: !updates;
        if cur c = Comma then next c
    | got -> Lex.fail "unexpected token %s in nextState object" (tok_to_string got)
  done;
  expect c RBrace;
  if wrapped then expect c RParen;
  if cur c = Ident "as" then (
    next c;
    skip_type_until c [ Semi ]);
  (!spread_state, !target_state, List.rev !updates)

let parse_command_obj c =
  expect c LBrace;
  let tag = ref None in
  let fields = ref [] in
  while cur c <> RBrace do
    let key = expect_ident c in
    expect c Colon;
    if key = "tag" then tag := Some (expect_str c) else fields := (key, parse_expr c) :: !fields;
    if cur c = Comma then next c
  done;
  expect c RBrace;
  match !tag with
  | Some cmd_tag -> { cmd_tag; cmd_fields = List.rev !fields }
  | None -> Lex.fail "command object missing tag field"

let parse_commands_list c =
  expect c LBracket;
  let cmds = ref [] in
  while cur c <> RBracket do
    cmds := parse_command_obj c :: !cmds;
    if cur c = Comma then next c
  done;
  expect c RBracket;
  List.rev !cmds

let parse_return_outcome c ~next_state_info =
  expect_kw c "return";
  expect c LBrace;
  let outcome_kind = ref None in
  let rule = ref None in
  let reason = ref "" in
  let commands = ref [] in
  while cur c <> RBrace do
    let key = expect_ident c in
    (match key with
    | "outcome" ->
        expect c Colon;
        outcome_kind := Some (expect_str c)
    | "rule" ->
        expect c Colon;
        rule := Some (expect_str c)
    | "reason" ->
        expect c Colon;
        reason := expect_str c
    | "commands" ->
        expect c Colon;
        commands := parse_commands_list c
    | "state" ->
        if cur c = Colon then (
          next c;
          ignore (expect_ident c))
    | other -> Lex.fail "unexpected return field %S" other);
    if cur c = Comma then next c
  done;
  expect c RBrace;
  expect c Semi;
  match (!outcome_kind, !rule, next_state_info) with
  | Some "transitioned", Some rule, Some (spread_state, target_state, updates) ->
      Transitioned { rule; spread_state; target_state; updates; commands = !commands }
  | Some "rejected", Some rule, None -> Rejected { rule; reason = !reason }
  | Some "ignored", Some rule, None -> Ignored { rule; reason = !reason }
  | Some k, _, _ -> Lex.fail "invalid return outcome %S" k
  | None, _, _ -> Lex.fail "return object missing outcome"

let parse_branch c =
  expect_kw c "if";
  expect c LParen;
  let guard = parse_expr c in
  expect c RParen;
  expect c LBrace;
  let next_state_info =
    match cur c with
    | Ident "const" ->
        next c;
        expect_kw c "nextState";
        if cur c = Colon then (
          next c;
          skip_type_until c [ Eq ]);
        expect c Eq;
        let info = parse_next_state_object c in
        expect c Semi;
        Some info
    | _ -> None
  in
  let outcome = parse_return_outcome c ~next_state_info in
  expect c RBrace;
  { guard; outcome }

let parse_unhandled_return c =
  expect_kw c "return";
  expect c LBrace;
  expect_kw c "outcome";
  expect c Colon;
  let kind = expect_str c in
  if kind <> "unhandled" then Lex.fail "expected trailing unhandled return, got %S" kind;
  expect c Comma;
  expect_kw c "state";
  if cur c = Colon then (
    next c;
    expect_kw c "state");
  if cur c = Comma then next c;
  expect c RBrace;
  expect c Semi

type case_body = Inline of Core_ir.branch list | Delegated of string
type parsed_case = { event : string; body : case_body }

let parse_branches c =
  let branches = ref [] in
  while cur c = Ident "if" do
    branches := parse_branch c :: !branches
  done;
  parse_unhandled_return c;
  expect c RBrace;
  List.rev !branches

let parse_case c =
  expect_kw c "case";
  let event = expect_str c in
  expect c Colon;
  match cur c with
  | LBrace ->
      next c;
      { event; body = Inline (parse_branches c) }
  | Ident "return" ->
      (* A router case: return __onEvent(state, event, ...); *)
      next c;
      let handler = expect_ident c in
      skip_balanced c LParen RParen;
      expect c Semi;
      { event; body = Delegated handler }
  | got -> Lex.fail "expected a case body, got %s" (tok_to_string got)

let parse_switch c =
  expect_kw c "switch";
  expect c LParen;
  expect_kw c "event";
  expect c Dot;
  expect_kw c "tag";
  expect c RParen;
  expect c LBrace;
  let cases = ref [] in
  while cur c = Ident "case" do
    cases := parse_case c :: !cases
  done;
  expect c RBrace;
  List.rev !cases

(* A focused per-event handler's branches *)
let parse_handler src name =
  match find_function_start src name with
  | None -> Lex.fail "no handler function %S in TypeScript source" name
  | Some start ->
      let toks = tokenize src start in
      let c = of_tokens toks in
      expect_kw c "function";
      expect_kw c name;
      skip_balanced c LParen RParen;
      if cur c = Colon then (
        next c;
        skip_type_until c [ LBrace ]);
      expect c LBrace;
      parse_branches c

let expand_cases src cases =
  List.map
    (fun (pc : parsed_case) ->
      let branches =
        match pc.body with
        | Inline branches -> branches
        | Delegated handler -> parse_handler src handler
      in
      { Core_ir.event = pc.event; branches })
    cases

let parse_step src =
  match find_step_start src with
  | None -> Error "no `export function step(` found in TypeScript source"
  | Some start -> (
      try
        let toks = tokenize src start in
        let c = of_tokens toks in
        expect_kw c "export";
        expect_kw c "function";
        expect_kw c "step";
        skip_balanced c LParen RParen;
        if cur c = Colon then (
          next c;
          skip_type_until c [ LBrace ]);
        expect c LBrace;
        let cases =
          match cur c with
          | Ident "return" -> (
              next c;
              match cur c with
              | LBrace ->
                  (* Zero-event spec: return { outcome: "unhandled", state }; *)
                  expect c LBrace;
                  expect_kw c "outcome";
                  expect c Colon;
                  let kind = expect_str c in
                  if kind <> "unhandled" then Lex.fail "expected unhandled return, got %S" kind;
                  expect c Comma;
                  expect_kw c "state";
                  if cur c = Comma then next c;
                  expect c RBrace;
                  expect c Semi;
                  []
              | _ ->
                  (* Wrapped in withContracts<...>(() => { switch ... }, ...) *)
                  expect_kw c "withContracts";
                  if cur c = Lt then skip_balanced c Lt Gt;
                  expect c LParen;
                  expect c LParen;
                  expect c RParen;
                  expect c Arrow;
                  expect c LBrace;
                  let cases = parse_switch c in
                  expect c RBrace;
                  cases)
          | Ident "switch" -> parse_switch c
          | got -> Lex.fail "expected `switch` or `return`, got %s" (tok_to_string got)
        in
        Ok { Core_ir.cases = expand_cases src cases }
      with Lex.Parse_error msg -> Error msg)
