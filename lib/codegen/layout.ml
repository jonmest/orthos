type t =
  | Empty
  | Line of string
  | Seq of t list
  | Indent of int * t
  | Fit of string * int * t
  | Wrap of string * string * t

let empty = Empty
let line s = Line s
let linef fmt = Printf.ksprintf line fmt
let blank = Line ""
let concat ts = Seq ts
let indent ?(by = 4) t = Indent (by, t)
let when_ c f = if c then f () else Empty

let fit ?measure ~flat broken =
  Fit (flat, Option.value measure ~default:(String.length flat), broken)

let wrap ~prefix ~suffix t = Wrap (prefix, suffix, t)

let text s =
  let lines = String.split_on_char '\n' s in
  let lines = match List.rev lines with "" :: rest -> List.rev rest | _ :: _ | [] -> lines in
  Seq (List.map line lines)

let rec render_into buf ~width col = function
  | Empty -> ()
  | Line "" -> Buffer.add_char buf '\n'
  | Line s ->
      Buffer.add_string buf (String.make col ' ');
      Buffer.add_string buf s;
      Buffer.add_char buf '\n'
  | Seq ts -> List.iter (render_into buf ~width col) ts
  | Indent (by, t) -> render_into buf ~width (col + by) t
  | Fit (flat, measure, broken) ->
      if col + measure <= width then render_into buf ~width col (Line flat)
      else render_into buf ~width col broken
  | Wrap (prefix, suffix, t) ->
      let hang = String.length prefix in
      let inner = Buffer.create 256 in
      render_into inner ~width (col + hang) t;
      (* every rendered line ends in a newline, so the split ends with an empty element *)
      let rendered = String.split_on_char '\n' (Buffer.contents inner) in
      let last = List.length rendered - 2 in
      let lines = List.filteri (fun i _ -> i <= last) rendered in
      let put i l =
        if i = 0 then begin
          (* the first line moves back under the surrounding indentation, then takes the prefix;
             a blank first line carries no indentation to strip *)
          let skip = min (col + hang) (String.length l) in
          Buffer.add_string buf (String.make col ' ');
          Buffer.add_string buf prefix;
          Buffer.add_string buf (String.sub l skip (String.length l - skip))
        end
        else Buffer.add_string buf l;
        if i = last then Buffer.add_string buf suffix;
        Buffer.add_char buf '\n'
      in
      List.iteri put lines

let render ?(width = 100) t =
  let buf = Buffer.create 4096 in
  render_into buf ~width 0 t;
  Buffer.contents buf
