module Names = Set.Make (String)

type t = Names.t

let is_identifier_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '$' -> true
  | _ -> false

(* The first position from [i] on where [stop] holds, or the end of [code] *)
let rec skip_until code stop i =
  if i >= String.length code || stop i then i else skip_until code stop (i + 1)

let starts_at code i prefix =
  i + String.length prefix <= String.length code
  && String.sub code i (String.length prefix) = prefix

(* The position after the string literal whose opening quote is just before [i] *)
let rec after_string code i =
  if i >= String.length code then i
  else
    match code.[i] with
    | '\\' -> after_string code (i + 2)
    | '"' -> i + 1
    | _ -> after_string code (i + 1)

(* [x.name], but not the spread [...name] *)
let is_member code start =
  start > 0 && code.[start - 1] = '.' && not (start > 1 && code.[start - 2] = '.')

(* [name:], as emitted for keys and declarations; the [:] of a ternary follows a space *)
let is_declared code stop = stop < String.length code && code.[stop] = ':'

let of_code code =
  let rec scan i names =
    if i >= String.length code then names
    else if starts_at code i "//" then scan (skip_until code (fun j -> code.[j] = '\n') i) names
    else if starts_at code i "/*" then
      scan (skip_until code (fun j -> starts_at code j "*/") (i + 2) + 2) names
    else if code.[i] = '"' then scan (after_string code (i + 1)) names
    else if is_identifier_char code.[i] then
      let stop = skip_until code (fun j -> not (is_identifier_char code.[j])) i in
      let read = not (is_member code i || is_declared code stop) in
      scan stop (if read then Names.add (String.sub code i (stop - i)) names else names)
    else scan (i + 1) names
  in
  scan 0 Names.empty

let read_by layout = of_code (Layout.render layout)
let mem names name = Names.mem name names
let parameter names name = if mem names name then name else "_" ^ name
