type kind =
  | State
  | Event
  | Command
  | Field
  | Entity
  | Enum
  | Enum_value of string
  | Named_type
  | Predicate
  | Function
  | Const
  | Config
  | Rule
  | Import

type symbol = { name : string; kind : kind; line : int; col : int; end_line : int; decl : string }

type t = {
  lines : string array;
  symbols : symbol list;
  imports : (string * string) list;  (** alias, path as written *)
}

(* --- Tokens ---

   A deliberately small scanner instead of the parser: the AST carries no
   source positions for most declarations, and an editor must keep working
   on a document that does not parse. It reads only what declarations need. *)

type tk = Ident of string | Rule_tag of string | Str of string | Punct of char
type token = { tk : tk; tline : int; tcol : int; start : int; stop : int }

let is_ident_start = function 'A' .. 'Z' | 'a' .. 'z' | '_' -> true | _ -> false
let is_ident_char = function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false
let is_tag_char = function 'A' .. 'Z' | '0' .. '9' | '-' | '_' -> true | _ -> false

let tokenize text =
  let n = String.length text in
  let tokens = ref [] in
  let line = ref 0 and bol = ref 0 and first_on_line = ref true in
  let add tk start stop =
    tokens := { tk; tline = !line; tcol = start - !bol; start; stop } :: !tokens;
    first_on_line := false
  in
  let rec skip_while p i = if i < n && p text.[i] then skip_while p (i + 1) else i in
  let rec go i =
    if i >= n then ()
    else
      match text.[i] with
      | '\n' ->
          incr line;
          bol := i + 1;
          first_on_line := true;
          go (i + 1)
      | ' ' | '\t' | '\r' -> go (i + 1)
      | '/' when i + 1 < n && text.[i + 1] = '/' -> go (skip_while (fun c -> c <> '\n') i)
      | '"' ->
          let j = skip_while (fun c -> c <> '"' && c <> '\n') (i + 1) in
          let stop = if j < n && text.[j] = '"' then j + 1 else j in
          add (Str (String.sub text (i + 1) (max 0 (j - i - 1)))) i stop;
          go stop
      | '['
        when !first_on_line
             &&
             let j = skip_while is_tag_char (i + 1) in
             j > i + 1 && j < n && text.[j] = ']' ->
          let j = skip_while is_tag_char (i + 1) in
          add (Rule_tag (String.sub text (i + 1) (j - i - 1))) i (j + 1);
          go (j + 1)
      | c when is_ident_start c ->
          let j = skip_while is_ident_char i in
          add (Ident (String.sub text i (j - i))) i j;
          go j
      | c when c >= '0' && c <= '9' -> go (skip_while is_ident_char i)
      | c ->
          add (Punct c) i (i + 1);
          go (i + 1)
  in
  go 0;
  Array.of_list (List.rev !tokens)

(* --- Declarations --- *)

let normalize_space s =
  String.split_on_char ' ' (String.map (function '\n' | '\r' | '\t' -> ' ' | c -> c) s)
  |> List.filter (( <> ) "")
  |> String.concat " "

(* The items of the block opened by the [{] at token [open_at]: for each
   item the index of its first token and of its last, plus the index of the
   closing [}]. Items are separated by commas outside any nesting. *)
let block_items tokens open_at =
  let n = Array.length tokens in
  let rec go i depth item_start acc =
    if i >= n then (List.rev acc, n)
    else
      match tokens.(i).tk with
      | Punct ('{' | '(' | '[') -> go (i + 1) (depth + 1) item_start acc
      | Punct (')' | ']') -> go (i + 1) (depth - 1) item_start acc
      | Punct '}' when depth = 0 ->
          let acc = if item_start < i then (item_start, i - 1) :: acc else acc in
          (List.rev acc, i)
      | Punct '}' -> go (i + 1) (depth - 1) item_start acc
      | Punct ',' when depth = 0 ->
          let acc = if item_start < i then (item_start, i - 1) :: acc else acc in
          go (i + 1) depth (i + 1) acc
      | Punct _ | Ident _ | Rule_tag _ | Str _ -> go (i + 1) depth item_start acc
  in
  go (open_at + 1) 0 (open_at + 1) []

type scan = { text : string; tokens : token array; rows : string array }

let symbol scan ?end_line ?decl name kind (tok : token) =
  let decl =
    match decl with
    | Some d -> d
    | None -> normalize_space (String.sub scan.text tok.start (tok.stop - tok.start))
  in
  {
    name;
    kind;
    line = tok.tline;
    col = tok.tcol;
    end_line = Option.value end_line ~default:tok.tline;
    decl;
  }

let slice scan a b =
  normalize_space
    (String.sub scan.text scan.tokens.(a).start (scan.tokens.(b).stop - scan.tokens.(a).start))

(* The lines [first] to [last], trimmed, as the text of a declaration *)
let lines_text scan first last =
  Array.sub scan.rows first (last - first + 1)
  |> Array.to_list |> List.map String.trim |> String.concat "\n"

(* Each item of a block names a symbol when its first token is an
   identifier (and, for entity fields, a colon follows: [Map<K, V>]
   contains commas that are not item separators of the entity) *)
let declare_items scan open_at ~needs_colon kind_of =
  let tokens = scan.tokens in
  let items, _ = block_items tokens open_at in
  List.filter_map
    (fun (a, b) ->
      match tokens.(a).tk with
      | Ident name when (not needs_colon) || (a + 1 <= b && tokens.(a + 1).tk = Punct ':') ->
          Some
            (symbol scan ~end_line:tokens.(b).tline ~decl:(slice scan a b) name (kind_of name)
               tokens.(a))
      | Ident _ | Rule_tag _ | Str _ | Punct _ -> None)
    items

let entity_symbols scan i =
  match scan.tokens.(i + 1).tk with
  | Ident name ->
      symbol scan ~decl:("entity " ^ name) name Entity scan.tokens.(i + 1)
      :: declare_items scan (i + 2) ~needs_colon:true (fun _ -> Field)
  | Rule_tag _ | Str _ | Punct _ -> []

let enum_symbols scan i =
  match scan.tokens.(i + 1).tk with
  | Ident name ->
      let _, close = block_items scan.tokens (i + 2) in
      let last = min (Array.length scan.tokens - 1) close in
      symbol scan ~end_line:scan.tokens.(last).tline ~decl:(slice scan i last) name Enum
        scan.tokens.(i + 1)
      :: declare_items scan (i + 2) ~needs_colon:false (fun _ -> Enum_value name)
  | Rule_tag _ | Str _ | Punct _ -> []

(* Declared on one line: the declaration is the rest of it *)
let one_line_symbols scan i keyword =
  let tokens = scan.tokens in
  match tokens.(i + 1).tk with
  | Ident name ->
      let row = scan.rows.(min tokens.(i).tline (Array.length scan.rows - 1)) in
      let decl =
        normalize_space (String.sub row tokens.(i).tcol (String.length row - tokens.(i).tcol))
      in
      let kind =
        match keyword with
        | "define" -> Predicate
        | "const" -> Const
        | "type" -> Named_type
        | _ -> Config
      in
      [ symbol scan ~decl name kind tokens.(i + 1) ]
  | Rule_tag _ | Str _ | Punct _ -> []

(* [pure fn name(...) -> T], then its requires and ensures lines *)
let pure_fn_symbols scan i =
  match (scan.tokens.(i + 1).tk, scan.tokens.(i + 2).tk) with
  | Ident "fn", Ident name ->
      let is_clause l =
        l < Array.length scan.rows
        &&
        let t = String.trim scan.rows.(l) in
        String.starts_with ~prefix:"requires" t || String.starts_with ~prefix:"ensures" t
      in
      let rec last l = if is_clause (l + 1) then last (l + 1) else l in
      let start = scan.tokens.(i).tline in
      let end_line = last start in
      [
        symbol scan ~end_line ~decl:(lines_text scan start end_line) name Function
          scan.tokens.(i + 2);
      ]
  | _ -> []

let import_symbols scan i =
  match (scan.tokens.(i + 1).tk, scan.tokens.(i + 2).tk, scan.tokens.(i + 3).tk) with
  | Str _, Ident "as", Ident alias ->
      [ symbol scan ~decl:(slice scan i (i + 3)) alias Import scan.tokens.(i + 3) ]
  | _ -> []

(* A rule runs to the next blank line, comment or rule *)
let rule_symbols scan i id =
  let continues l =
    l < Array.length scan.rows
    &&
    let t = String.trim scan.rows.(l) in
    t <> "" && (not (String.starts_with ~prefix:"//" t)) && not (String.starts_with ~prefix:"[" t)
  in
  let rec last l = if continues (l + 1) then last (l + 1) else l in
  let first = scan.tokens.(i).tline in
  let end_line = last first in
  [ symbol scan ~end_line ~decl:(lines_text scan first end_line) id Rule scan.tokens.(i) ]

let symbols_at scan i =
  let tokens = scan.tokens in
  let n = Array.length tokens in
  match tokens.(i).tk with
  | Ident (("states" | "events" | "commands") as block)
    when i + 1 < n && tokens.(i + 1).tk = Punct '{' ->
      declare_items scan (i + 1) ~needs_colon:false (fun _ ->
          match block with "states" -> State | "events" -> Event | _ -> Command)
  | Ident "entity" when i + 2 < n && tokens.(i + 2).tk = Punct '{' -> entity_symbols scan i
  | Ident "enum" when i + 2 < n && tokens.(i + 2).tk = Punct '{' -> enum_symbols scan i
  | Ident (("define" | "const" | "config" | "type") as keyword) when i + 1 < n ->
      one_line_symbols scan i keyword
  | Ident "pure" when i + 2 < n -> pure_fn_symbols scan i
  | Ident "import" when i + 3 < n -> import_symbols scan i
  | Rule_tag id -> rule_symbols scan i id
  | Ident _ | Str _ | Punct _ -> []

let symbols_of text tokens (rows : string array) =
  let scan = { text; tokens; rows } in
  List.concat_map (symbols_at scan) (List.init (Array.length tokens) Fun.id)

(* Each [import "path" as alias] *)
let imports_of tokens =
  let n = Array.length tokens in
  List.filter_map
    (fun i ->
      if i + 3 >= n then None
      else
        match (tokens.(i).tk, tokens.(i + 1).tk, tokens.(i + 2).tk, tokens.(i + 3).tk) with
        | Ident "import", Str path, Ident "as", Ident alias -> Some (alias, path)
        | _ -> None)
    (List.init n Fun.id)

let of_text text =
  let lines = Text.lines text in
  let tokens = tokenize text in
  { lines; symbols = symbols_of text tokens lines; imports = imports_of tokens }

let symbols t = t.symbols
let lines t = t.lines

let is_declaration_kind = function
  | State | Event | Command | Field | Entity | Enum | Named_type | Predicate | Function | Const
  | Config | Import ->
      true
  | Enum_value _ | Rule -> false

let find t name = List.filter (fun s -> s.name = name && is_declaration_kind s.kind) t.symbols
let find_rule t id = List.find_opt (fun s -> s.name = id && s.kind = Rule) t.symbols

let find_enum_value t ~enum value =
  List.filter (fun s -> s.name = value && s.kind = Enum_value enum) t.symbols

let import_path t alias = List.assoc_opt alias t.imports

let import_line t alias =
  List.find_map
    (fun s -> if s.kind = Import && s.name = alias then Some (s.line + 1) else None)
    t.symbols

let kind_label = function
  | State -> "state"
  | Event -> "event"
  | Command -> "command"
  | Field -> "field"
  | Entity -> "entity"
  | Enum -> "enum"
  | Enum_value e -> "value of enum " ^ e
  | Named_type -> "type"
  | Predicate -> "predicate"
  | Function -> "pure function"
  | Const -> "constant"
  | Config -> "configuration value"
  | Rule -> "rule"
  | Import -> "import"

(* --- What is under the cursor --- *)

type target =
  | Declared of symbol list
  | Rule_id of symbol
  | Finding_kind of Ears.Finding.kind
  | Qualified of { alias : string; name : string }

(* The maximal run around byte column [col] of characters satisfying [p] *)
let run_at p row col =
  let n = String.length row in
  let col = min col n in
  let start = ref col in
  while !start > 0 && p row.[!start - 1] do
    decr start
  done;
  let stop = ref col in
  while !stop < n && p row.[!stop] do
    incr stop
  done;
  if !start = !stop then None else Some (!start, !stop)

let is_kebab_char c = is_ident_char c || c = '-'

let trim_dashes row (a, b) =
  let a = ref a and b = ref b in
  while !a < !b && row.[!a] = '-' do
    incr a
  done;
  while !b > !a && row.[!b - 1] = '-' do
    decr b
  done;
  (!a, !b)

let resolve t ~line ~col =
  if line < 0 || line >= Array.length t.lines then None
  else
    let row = t.lines.(line) in
    let sub (a, b) = String.sub row a (b - a) in
    let kebab = Option.map (trim_dashes row) (run_at is_kebab_char row col) in
    match kebab with
    | None -> None
    | Some span -> (
        let word = sub span in
        let rule = if word = "" then None else find_rule t word in
        match rule with
        | Some r -> Some (Rule_id r)
        | None -> (
            match Ears.Finding.kind_of_string word with
            | Some kind when find t word = [] -> Some (Finding_kind kind)
            | Some _ | None -> (
                match run_at is_ident_char row col with
                | None -> None
                | Some (a, b) -> (
                    let ident = String.sub row a (b - a) in
                    let qualifier_before =
                      if a >= 2 && String.sub row (a - 2) 2 = "::" then
                        Option.map
                          (fun (qa, qb) -> String.sub row qa (qb - qa))
                          (run_at is_ident_char row (a - 2))
                      else None
                    in
                    match qualifier_before with
                    | Some q -> (
                        match find_enum_value t ~enum:q ident with
                        | _ :: _ as values -> Some (Declared values)
                        | [] ->
                            if List.exists (fun s -> s.kind = Import && s.name = q) t.symbols then
                              Some (Qualified { alias = q; name = ident })
                            else None)
                    | None -> (
                        match find t ident with [] -> None | symbols -> Some (Declared symbols))))))
