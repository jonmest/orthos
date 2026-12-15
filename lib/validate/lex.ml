(* Scanners shared by the three step parsers. Each takes the source and a position and returns the
   position after what it consumed. *)

exception Parse_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Parse_error s)) fmt

let find src needle =
  let nlen = String.length needle and slen = String.length src in
  let rec scan i =
    if i + nlen > slen then None else if String.sub src i nlen = needle then Some i else scan (i + 1)
  in
  scan 0

let parse f = try Ok (f ()) with Parse_error msg -> Error msg
let is_digit = function '0' .. '9' -> true | _ -> false

let span src i accept =
  let len = String.length src in
  let j = ref i in
  while !j < len && accept src.[!j] do
    incr j
  done;
  (String.sub src i (!j - i), !j)

let skip_line_comment src i = snd (span src i (fun c -> c <> '\n'))

let skip_block_comment src i =
  let len = String.length src in
  let i = ref i in
  while !i + 1 < len && not (src.[!i] = '*' && src.[!i + 1] = '/') do
    incr i
  done;
  min len (!i + 2)

let read_string src i =
  let len = String.length src in
  let i = ref i in
  let buf = Buffer.create 32 in
  while !i < len && src.[!i] <> '"' do
    if src.[!i] = '\\' && !i + 1 < len then (
      incr i;
      (match src.[!i] with
      | 'n' -> Buffer.add_char buf '\n'
      | 'r' -> Buffer.add_char buf '\r'
      | 't' -> Buffer.add_char buf '\t'
      | c -> Buffer.add_char buf c);
      incr i)
    else (
      Buffer.add_char buf src.[!i];
      incr i)
  done;
  if !i >= len then None else Some (Buffer.contents buf, !i + 1)

let is_space = function ' ' | '\t' | '\r' | '\n' -> true | _ -> false

type 'tok lexed = Skip of int | Token of 'tok * int | Last of 'tok

let punctuation table =
  List.stable_sort (fun (a, _) (b, _) -> compare (String.length b) (String.length a)) table

let match_punct table src i =
  let len = String.length src in
  List.find_map
    (fun (text, tok) ->
      let n = String.length text in
      if i + n <= len && String.sub src i n = text then Some (tok, i + n) else None)
    table

let tokenize ~eof src start scan =
  let len = String.length src in
  let rec go i acc =
    if i >= len then List.rev (eof :: acc)
    else
      match scan i with
      | Skip next -> go next acc
      | Token (tok, next) -> go next (tok :: acc)
      | Last tok -> List.rev (eof :: tok :: acc)
  in
  Array.of_list (go start [])
