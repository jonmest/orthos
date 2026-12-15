type reader = { fd : Unix.file_descr; pending : Buffer.t; chunk : Bytes.t }

let reader fd = { fd; pending = Buffer.create 4096; chunk = Bytes.create 65536 }

type event = Frame of string | Bad_frame of string | Idle | Closed

let header_end = "\r\n\r\n"

let find_sub s ~from sub =
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i + m > n then None else if String.sub s i m = sub then Some i else go (i + 1)
  in
  go from

(* The value of the [Content-Length] header of a header block *)
let content_length headers =
  String.split_on_char '\n' headers
  |> List.find_map (fun line ->
      let line = String.trim line in
      match String.index_opt line ':' with
      | Some i when String.lowercase_ascii (String.trim (String.sub line 0 i)) = "content-length" ->
          Some (String.trim (String.sub line (i + 1) (String.length line - i - 1)))
      | Some _ | None -> None)

(* Drop the bytes of a frame we cannot read, up to the next place that looks
   like the start of a header block (or everything buffered, if none) *)
let resync r contents =
  let rest =
    match find_sub contents ~from:1 "Content-Length" with
    | Some i -> String.sub contents i (String.length contents - i)
    | None -> ""
  in
  Buffer.clear r.pending;
  Buffer.add_string r.pending rest

let take r n =
  let contents = Buffer.contents r.pending in
  Buffer.clear r.pending;
  Buffer.add_string r.pending (String.sub contents n (String.length contents - n))

(* The next complete frame in the buffer, if there is one *)
let try_frame r =
  let contents = Buffer.contents r.pending in
  match find_sub contents ~from:0 header_end with
  | None -> None
  | Some stop -> (
      let headers = String.sub contents 0 stop and body_start = stop + String.length header_end in
      match content_length headers with
      | None ->
          resync r contents;
          Some (Bad_frame "missing Content-Length header")
      | Some value -> (
          match int_of_string_opt value with
          | Some len when len >= 0 ->
              if String.length contents - body_start >= len then (
                let body = String.sub contents body_start len in
                take r (body_start + len);
                Some (Frame body))
              else None
          | Some _ | None ->
              resync r contents;
              Some (Bad_frame (Printf.sprintf "invalid Content-Length %S" value))))

let rec next r ~timeout =
  match try_frame r with
  | Some event -> event
  | None -> (
      let ready, _, _ =
        try Unix.select [ r.fd ] [] [] (Option.value timeout ~default:(-1.))
        with Unix.Unix_error (Unix.EINTR, _, _) -> ([], [], [])
      in
      match ready with
      | [] -> if timeout = None then next r ~timeout else Idle
      | _ -> (
          match Unix.read r.fd r.chunk 0 (Bytes.length r.chunk) with
          | 0 -> Closed
          | n ->
              Buffer.add_subbytes r.pending r.chunk 0 n;
              next r ~timeout
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> next r ~timeout
          | exception Unix.Unix_error _ -> Closed))

let write oc json =
  let body = Yojson.Safe.to_string json in
  Printf.fprintf oc "Content-Length: %d\r\n\r\n%s" (String.length body) body;
  flush oc
