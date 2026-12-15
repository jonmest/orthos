let snake_case name =
  let len = String.length name in
  let buf = Buffer.create (len + 4) in
  let is_upper c = c >= 'A' && c <= 'Z' in
  let is_lower c = c >= 'a' && c <= 'z' in
  let is_digit c = c >= '0' && c <= '9' in
  for i = 0 to len - 1 do
    let c = name.[i] in
    if is_upper c then (
      if
        i > 0
        && (is_lower name.[i - 1]
           || is_digit name.[i - 1]
           || (is_upper name.[i - 1] && i + 1 < len && is_lower name.[i + 1]))
      then Buffer.add_char buf '_';
      Buffer.add_char buf (Char.lowercase_ascii c))
    else Buffer.add_char buf c
  done;
  Buffer.contents buf

let lower_camel name =
  match String.split_on_char '_' name with
  | [] -> name
  | first :: rest ->
      String.uncapitalize_ascii first ^ String.concat "" (List.map String.capitalize_ascii rest)

let upper_camel name =
  String.split_on_char '_' name |> List.map String.capitalize_ascii |> String.concat ""
