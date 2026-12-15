let read_file path =
  let ic = open_in path in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let write_file path content =
  let oc = open_out path in
  Fun.protect ~finally:(fun () -> close_out oc) (fun () -> output_string oc content)

let ( let* ) = Result.bind
let plural n word = Printf.sprintf "%d %s%s" n word (if n = 1 then "" else "s")

(* Write [content] to [out_opt], or print it when there is none *)
let output_document out_opt ~what content =
  (match out_opt with
  | None -> print_string content
  | Some out_path ->
      write_file out_path content;
      Printf.eprintf "OK: generated %s %s\n" what out_path);
  0

let print_json json = print_endline (Yojson.Safe.pretty_to_string json)

(* A flag that belongs to a mode of the command is refused outside it, never
   ignored *)
let only_with ~mode flags =
  match List.filter_map (fun (name, given) -> if given then Some name else None) flags with
  | [] -> None
  | names -> Some (Printf.sprintf "%s only with %s" (String.concat ", " names) mode)

let run_unless_misused misuse run =
  match List.find_map Fun.id misuse with
  | Some message -> `Error (true, message)
  | None -> `Ok (run ())
