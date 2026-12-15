module type TOKEN = sig
  type t

  val eof : t
  val to_string : t -> string
  val ident : t -> string option
  val str : t -> string option
end

module Make (T : TOKEN) = struct
  type t = { toks : T.t array; mutable pos : int }

  let of_tokens toks = { toks; pos = 0 }
  let at c i = if i < Array.length c.toks then c.toks.(i) else T.eof
  let cur c = at c c.pos
  let peek c n = at c (c.pos + n)
  let next c = if c.pos < Array.length c.toks then c.pos <- c.pos + 1

  let expect c expected =
    let got = cur c in
    if got = expected then next c
    else Lex.fail "expected %s, got %s" (T.to_string expected) (T.to_string got)

  let expect_ident c =
    match T.ident (cur c) with
    | Some s ->
        next c;
        s
    | None -> Lex.fail "expected identifier, got %s" (T.to_string (cur c))

  let expect_kw c kw =
    match T.ident (cur c) with
    | Some s when s = kw -> next c
    | Some _ | None -> Lex.fail "expected %S, got %s" kw (T.to_string (cur c))

  let expect_str c =
    match T.str (cur c) with
    | Some s ->
        next c;
        s
    | None -> Lex.fail "expected string literal, got %s" (T.to_string (cur c))

  let skip_balanced c open_t close_t =
    expect c open_t;
    let rec go depth =
      if depth > 0 then
        let t = cur c in
        if t = T.eof then
          Lex.fail "unexpected EOF while skipping %s...%s" (T.to_string open_t)
            (T.to_string close_t)
        else (
          next c;
          go (if t = open_t then depth + 1 else if t = close_t then depth - 1 else depth))
    in
    go 1
end
