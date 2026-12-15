let lines text =
  String.split_on_char '\n' text
  |> List.map (fun l ->
      let n = String.length l in
      if n > 0 && l.[n - 1] = '\r' then String.sub l 0 (n - 1) else l)
  |> Array.of_list

(* UTF-16 code units of the UTF-8 bytes [s.[0..len-1]]: 4-byte sequences are
   a surrogate pair, every other sequence is one unit *)
let utf16_units s ~first ~len =
  let units = ref 0 in
  for i = first to first + len - 1 do
    let c = Char.code s.[i] in
    if c land 0xC0 <> 0x80 then units := !units + if c >= 0xF0 then 2 else 1
  done;
  !units

let utf16_col line byte_col = utf16_units line ~first:0 ~len:(min byte_col (String.length line))
let utf16_length line = utf16_units line ~first:0 ~len:(String.length line)

let byte_col line utf16 =
  let n = String.length line in
  let rec go byte units =
    if byte >= n || units >= utf16 then byte
    else
      let c = Char.code line.[byte] in
      let width = if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3 else 4 in
      go (min n (byte + width)) (units + if c >= 0xF0 then 2 else 1)
  in
  go 0 0

let offset text ~line ~character =
  let ls = String.split_on_char '\n' text in
  let rec go l off = function
    | [] -> String.length text
    | row :: rest ->
        if l = line then off + byte_col row character
        else go (l + 1) (off + String.length row + 1) rest
  in
  go 0 0 ls

let apply_change text ~start ~stop replacement =
  let a = offset text ~line:(fst start) ~character:(snd start)
  and b = offset text ~line:(fst stop) ~character:(snd stop) in
  let a = min a b and b = max a b in
  String.sub text 0 a ^ replacement ^ String.sub text b (String.length text - b)
