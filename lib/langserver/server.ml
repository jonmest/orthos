module Finding = Ears.Finding

(* LSP error codes beyond JSON-RPC's *)
let server_not_initialized = -32002

type doc = {
  uri : string;
  path : string;  (** the file the URI names, which locates imports *)
  mutable text : string;
  mutable version : int;
  mutable symbols : Symbols.t;
  mutable evidence : Finding.evidence list option;  (** of the last finished run *)
  mutable due : float option;  (** when the next run should start *)
  mutable started : int option;  (** the version the last started run checks *)
}

type phase = Uninitialized | Running | Shut_down

type t = {
  docs : (string, doc) Hashtbl.t;
  debounce : float;
  mutable phase : phase;
  mutable exit_code : int option;
}

let create ?(debounce = 0.4) () =
  { docs = Hashtbl.create 8; debounce; phase = Uninitialized; exit_code = None }

(* --- Reading parameters: a bad request is an error value --- *)

let ( let* ) = Result.bind

let field name = function
  | `Assoc fields -> (
      match List.assoc_opt name fields with
      | Some v -> Ok v
      | None -> Error (Printf.sprintf "missing %S" name))
  | _ -> Error (Printf.sprintf "expected an object holding %S" name)

let string_of = function `String s -> Ok s | _ -> Error "expected a string"
let int_of = function `Int n -> Ok n | _ -> Error "expected an integer"
let list_of = function `List l -> Ok l | _ -> Error "expected an array"
let path_field names json = List.fold_left (fun acc n -> Result.bind acc (field n)) (Ok json) names

let uri_of params =
  let* v = path_field [ "textDocument"; "uri" ] params in
  string_of v

let position_of params =
  let* p = field "position" params in
  let* line = Result.bind (field "line" p) int_of in
  let* character = Result.bind (field "character" p) int_of in
  Ok (line, character)

(* --- URIs --- *)

let hex_value c =
  match c with
  | '0' .. '9' -> Some (Char.code c - 48)
  | 'a' .. 'f' -> Some (Char.code c - 87)
  | 'A' .. 'F' -> Some (Char.code c - 55)
  | _ -> None

let percent_decode s =
  let n = String.length s in
  let buf = Buffer.create n in
  let rec go i =
    if i < n then
      let escaped =
        if s.[i] = '%' && i + 2 <= n - 1 then
          match (hex_value s.[i + 1], hex_value s.[i + 2]) with
          | Some a, Some b -> Some ((a * 16) + b)
          | _ -> None
        else None
      in
      match escaped with
      | Some c ->
          Buffer.add_char buf (Char.chr c);
          go (i + 3)
      | None ->
          Buffer.add_char buf s.[i];
          go (i + 1)
  in
  go 0;
  Buffer.contents buf

(* The path a [file:] URI names; anything else has no directory to resolve
   imports against, so it gets a path in the current one *)
let path_of_uri uri =
  match String.starts_with ~prefix:"file://" uri with
  | false -> Filename.concat "." (Filename.basename (percent_decode uri))
  | true ->
      let rest = String.sub uri 7 (String.length uri - 7) in
      let rest =
        match String.index_opt rest '/' with
        | Some i -> String.sub rest i (String.length rest - i)
        | None -> rest
      in
      let path = percent_decode rest in
      (* file:///c:/dir/x.orthos *)
      if String.length path >= 3 && path.[0] = '/' && path.[2] = ':' then
        String.sub path 1 (String.length path - 1)
      else path

(* --- Locations --- *)

let position line character = `Assoc [ ("line", `Int line); ("character", `Int character) ]
let range a b = `Assoc [ ("start", a); ("end", b) ]

let row symbols line =
  let lines = Symbols.lines symbols in
  if line >= 0 && line < Array.length lines then lines.(line) else ""

let name_range symbols (s : Symbols.symbol) =
  let r = row symbols s.line in
  let start = Text.utf16_col r s.col in
  range (position s.line start) (position s.line (start + Text.utf16_length s.name))

(* A whole line, from its first non-blank character *)
let line_range symbols line =
  let r = row symbols line in
  let indent = ref 0 in
  while !indent < String.length r && (r.[!indent] = ' ' || r.[!indent] = '\t') do
    incr indent
  done;
  range (position line (Text.utf16_col r !indent)) (position line (Text.utf16_length r))

let location uri r = `Assoc [ ("uri", `String uri); ("range", r) ]

(* --- Diagnostics --- *)

let severity_number : Finding.severity -> int = function Error -> 1 | Warning -> 2 | Note -> 3

let message_of (f : Finding.finding) =
  let ids = match f.rule_ids with [] -> "" | ids -> "[" ^ String.concat ", " ids ^ "] " in
  (* the witness and the counterexample path, as format_finding prints them *)
  let bare = { f with witness = None; counterexample = None; other_order = None } in
  let head = Finding.format_finding bare and full = Finding.format_finding f in
  let details = String.sub full (String.length head) (String.length full - String.length head) in
  let suggestion =
    match f.suggestion with Some s -> "\n  suggested invariant: " ^ s.invariant | None -> ""
  in
  ids ^ f.message ^ details ^ suggestion

let diagnostic doc (f : Finding.finding) =
  let nlines = max 1 (Array.length (Symbols.lines doc.symbols)) in
  let line = match f.line with Some l -> max 0 (min (nlines - 1) (l - 1)) | None -> 0 in
  let related =
    List.filter_map
      (fun id ->
        match Symbols.find_rule doc.symbols id with
        | Some r when r.line <> line ->
            let first = List.hd (String.split_on_char '\n' r.decl) in
            Some
              (`Assoc
                 [
                   ("location", location doc.uri (line_range doc.symbols r.line));
                   ("message", `String ("rule " ^ id ^ ": " ^ first));
                 ])
        | Some _ | None -> None)
      f.rule_ids
  in
  `Assoc
    ([
       ("range", line_range doc.symbols line);
       ("severity", `Int (severity_number f.severity));
       ("code", `String (Finding.string_of_kind f.kind));
       ("source", `String "orthos");
       ("message", `String (message_of f));
     ]
    @ if related = [] then [] else [ ("relatedInformation", `List related) ])

let publish doc diagnostics =
  Jsonrpc.notification "textDocument/publishDiagnostics"
    (`Assoc
       [
         ("uri", `String doc.uri); ("version", `Int doc.version); ("diagnostics", `List diagnostics);
       ])

(* --- Hover --- *)

let string_of_level : Finding.level -> string = function
  | Proved how -> Printf.sprintf "proved (%s)" (Finding.string_of_proof_method how)
  | Bounded 0 -> "bounded (checked one step from valid states only)"
  | Bounded k -> Printf.sprintf "bounded (model-checked to depth %d)" k
  | Violated -> "violated"

let evidence_of doc id =
  Option.bind doc.evidence
    (List.find_map (fun (e : Finding.evidence) ->
         match e.subject with
         | Rule r when r = id -> Some e.level
         | Rule _ | Obligation _ | Correlation _ -> None))

let evidence_line doc id =
  match (doc.evidence, evidence_of doc id) with
  | _, Some level -> "evidence: **" ^ string_of_level level ^ "**"
  | Some _, None -> "not a safety rule: it has no evidence level"
  | None, None -> "evidence: not available (the spec has errors, or has not been checked yet)"

let code text = "```ears\n" ^ text ^ "\n```"

(* A name an import declares: the imported file, its declarations, and
   the one named, if the file can be read *)
let imported_declaration doc ~alias ~name =
  Option.bind (Symbols.import_path doc.symbols alias) (fun path ->
      let file = Filename.concat (Filename.dirname doc.path) path in
      match In_channel.with_open_bin file In_channel.input_all with
      | exception Sys_error _ -> None
      | text -> (
          let symbols = Symbols.of_text text in
          match Symbols.find symbols name with s :: _ -> Some (file, symbols, s) | [] -> None))

let uri_of_path path =
  let absolute = if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path else path in
  "file://" ^ absolute

let hover_text doc : Symbols.target -> string = function
  | Rule_id r ->
      Printf.sprintf "**%s** (rule), %s\n\n%s" r.name (evidence_line doc r.name) (code r.decl)
  | Declared symbols ->
      List.map
        (fun (s : Symbols.symbol) ->
          Printf.sprintf "%s\n\n%s declared on line %d" (code s.decl) (Symbols.kind_label s.kind)
            (s.line + 1))
        symbols
      |> String.concat "\n\n---\n\n"
  | Finding_kind kind ->
      let e = Finding.explanation kind in
      Printf.sprintf "**%s** (finding kind)\n\n%s\n\n**Typical fix:** %s"
        (Finding.string_of_kind kind) e.meaning e.fix
  | Qualified { alias; name } -> (
      match imported_declaration doc ~alias ~name with
      | Some (file, _, s) ->
          Printf.sprintf "%s\n\n%s of `%s`, declared in %s on line %d" (code s.decl)
            (Symbols.kind_label s.kind) alias file (s.line + 1)
      | None -> Printf.sprintf "**%s::%s**: declared in the file imported as `%s`" alias name alias)

let target_at doc params =
  let* line, character = position_of params in
  let col = Text.byte_col (row doc.symbols line) character in
  Ok (Symbols.resolve doc.symbols ~line ~col)

let hover doc params =
  let* target = target_at doc params in
  Ok
    (match target with
    | None -> `Null
    | Some target ->
        `Assoc
          [
            ( "contents",
              `Assoc [ ("kind", `String "markdown"); ("value", `String (hover_text doc target)) ] );
          ])

(* --- Definition, symbols, lenses --- *)

let definition doc params =
  let* target = target_at doc params in
  let symbols_to_json symbols =
    `List (List.map (fun s -> location doc.uri (name_range doc.symbols s)) symbols)
  in
  Ok
    (match target with
    | Some (Rule_id r) -> symbols_to_json [ r ]
    | Some (Declared symbols) -> symbols_to_json symbols
    | Some (Qualified { alias; name }) -> (
        match imported_declaration doc ~alias ~name with
        | Some (file, symbols, s) -> `List [ location (uri_of_path file) (name_range symbols s) ]
        | None -> `Null)
    | Some (Finding_kind _) | None -> `Null)

(* LSP SymbolKind numbers *)
let symbol_kind : Symbols.kind -> int = function
  | State | Enum_value _ -> 22 (* EnumMember *)
  | Event -> 24
  | Command -> 12 (* Function *)
  | Field -> 8
  | Entity -> 5 (* Class *)
  | Enum -> 10
  | Named_type -> 26 (* TypeParameter *)
  | Predicate | Function -> 12
  | Const | Config -> 14 (* Constant *)
  | Rule -> 14 (* Constant *)
  | Import -> 2 (* Module *)

let document_symbols doc =
  List.map
    (fun (s : Symbols.symbol) ->
      let first_line = List.hd (String.split_on_char '\n' s.decl) in
      let last = row doc.symbols s.end_line in
      `Assoc
        [
          ("name", `String s.name);
          ("detail", `String (if s.kind = Rule then Symbols.kind_label s.kind else first_line));
          ("kind", `Int (symbol_kind s.kind));
          ("range", range (position s.line 0) (position s.end_line (Text.utf16_length last)));
          ("selectionRange", name_range doc.symbols s);
        ])
    (Symbols.symbols doc.symbols)

let code_lenses doc =
  match doc.evidence with
  | None -> []
  | Some evidence ->
      List.filter_map
        (fun (e : Finding.evidence) ->
          match e.subject with
          | Obligation _ | Correlation _ -> None
          | Rule id ->
              Option.map
                (fun (r : Symbols.symbol) ->
                  `Assoc
                    [
                      ("range", range (position r.line 0) (position r.line 0));
                      ( "command",
                        `Assoc
                          [
                            ("title", `String ("orthos: " ^ string_of_level e.level));
                            ("command", `String "");
                          ] );
                    ])
                (Symbols.find_rule doc.symbols id))
        evidence

(* --- Documents --- *)

let set_text doc ~version text =
  doc.text <- text;
  doc.version <- version;
  doc.symbols <- Symbols.of_text text

let schedule doc ~at = doc.due <- Some (match doc.due with Some d -> min d at | None -> at)

let open_doc t ~now params =
  let* td = field "textDocument" params in
  let* uri = Result.bind (field "uri" td) string_of in
  let* text = Result.bind (field "text" td) string_of in
  let version = match field "version" td with Ok (`Int v) -> v | Ok _ | Error _ -> 0 in
  let doc =
    {
      uri;
      path = path_of_uri uri;
      text;
      version;
      symbols = Symbols.of_text text;
      evidence = None;
      due = None;
      started = None;
    }
  in
  Hashtbl.replace t.docs uri doc;
  schedule doc ~at:now;
  Ok ()

(* A change is the whole new text (the server asks for full sync), or, from
   a client that sends ranges anyway, edits applied in order *)
let apply_change current change =
  let* new_text = Result.bind (field "text" change) string_of in
  match field "range" change with
  | Error _ | Ok `Null -> Ok new_text
  | Ok r ->
      let corner name =
        let* p = field name r in
        let* line = Result.bind (field "line" p) int_of in
        let* character = Result.bind (field "character" p) int_of in
        Ok (line, character)
      in
      let* start = corner "start" in
      let* stop = corner "end" in
      Ok (Text.apply_change current ~start ~stop new_text)

let change_doc t ~now params =
  let* uri = uri_of params in
  let* changes = Result.bind (field "contentChanges" params) list_of in
  match Hashtbl.find_opt t.docs uri with
  | None -> Ok ()
  | Some doc ->
      let* text =
        List.fold_left
          (fun acc change ->
            let* current = acc in
            apply_change current change)
          (Ok doc.text) changes
      in
      let version =
        match path_field [ "textDocument"; "version" ] params with
        | Ok (`Int v) -> v
        | Ok _ | Error _ -> doc.version + 1
      in
      set_text doc ~version text;
      schedule doc ~at:(now +. t.debounce);
      Ok ()

let save_doc t ~now params =
  let* uri = uri_of params in
  (match Hashtbl.find_opt t.docs uri with
  | Some doc when doc.started <> Some doc.version -> schedule doc ~at:now
  | Some _ | None -> ());
  Ok ()

let close_doc t params =
  let* uri = uri_of params in
  match Hashtbl.find_opt t.docs uri with
  | None -> Ok []
  | Some doc ->
      Hashtbl.remove t.docs uri;
      Ok [ publish doc [] ]

(* --- Scheduling lint runs --- *)

type job = { job_uri : string; job_version : int; job_path : string; job_text : string }

let next_due t =
  Hashtbl.fold
    (fun _ doc acc ->
      match (doc.due, acc) with
      | Some d, Some a -> Some (min d a)
      | Some d, None -> Some d
      | None, acc -> acc)
    t.docs None

let take_due t ~now =
  let due =
    Hashtbl.fold
      (fun _ doc acc ->
        match (doc.due, acc) with
        | Some d, None when d <= now -> Some (d, doc)
        | Some d, Some (best, _) when d <= now && d < best -> Some (d, doc)
        | Some _, _ | None, _ -> acc)
      t.docs None
  in
  Option.map
    (fun (_, doc) ->
      doc.due <- None;
      doc.started <- Some doc.version;
      { job_uri = doc.uri; job_version = doc.version; job_path = doc.path; job_text = doc.text })
    due

let run_job job = Analyze.run ~path:job.job_path job.job_text

(* The diagnostics of a finished run, unless the document has moved on:
   a run is never interrupted, but its stale answer is dropped *)
let finish t job (result : Analyze.t) =
  match Hashtbl.find_opt t.docs job.job_uri with
  | Some doc when doc.version = job.job_version ->
      doc.evidence <- result.evidence;
      [ publish doc (List.map (diagnostic doc) result.findings) ]
  | Some _ | None -> []

(* --- Requests --- *)

let capabilities =
  `Assoc
    [
      ( "textDocumentSync",
        `Assoc
          [
            ("openClose", `Bool true);
            ("change", `Int 1);
            ("save", `Assoc [ ("includeText", `Bool false) ]);
          ] );
      ("hoverProvider", `Bool true);
      ("definitionProvider", `Bool true);
      ("documentSymbolProvider", `Bool true);
      ("codeLensProvider", `Assoc [ ("resolveProvider", `Bool false) ]);
      ("codeActionProvider", `Bool true);
    ]

let initialize_result =
  `Assoc
    [
      ("capabilities", capabilities);
      ("serverInfo", `Assoc [ ("name", `String "orthos"); ("version", `String "0.1.0") ]);
    ]

(* A request about a document: its result for a known document, [empty]
   for one the server was never told about *)
let with_doc t params ~empty f =
  let* uri = uri_of params in
  match Hashtbl.find_opt t.docs uri with None -> Ok empty | Some doc -> f doc

let code_actions (doc : doc) : Yojson.Safe.t list =
  match Ears.Parse.spec_of_string doc.text with
  | Error _ -> []
  | Ok spec ->
      if Ears.Finding.errors (Ears.Typecheck.check spec) <> [] then []
      else
        let rep = Spec_equiv.Simplify.analyze spec in
        let lines = Array.of_list (String.split_on_char '\n' doc.text) in
        let find_rule_line id =
          let tag = "[" ^ id ^ "]" in
          let rec first_from i =
            if i >= Array.length lines then None
            else if String.starts_with ~prefix:tag (String.trim lines.(i)) then Some i
            else first_from (i + 1)
          in
          first_from 0
        in
        List.filter_map
          (fun (s : Spec_equiv.Simplify.suggestion) ->
            match (s.kind, s.rule_ids) with
            | Drop_conjunct, [ id ] -> (
                match find_rule_line id with
                | None -> None
                | Some line_idx ->
                    let line_len = String.length lines.(line_idx) in
                    let edit =
                      `Assoc
                        [
                          ( "range",
                            `Assoc
                              [
                                ("start", `Assoc [ ("line", `Int line_idx); ("character", `Int 0) ]);
                                ( "end",
                                  `Assoc [ ("line", `Int line_idx); ("character", `Int line_len) ]
                                );
                              ] );
                          ("newText", `String s.after_text);
                        ]
                    in
                    Some
                      (`Assoc
                         [
                           ("title", `String ("Orthos: " ^ s.description));
                           ("kind", `String "refactor.rewrite");
                           ("edit", `Assoc [ ("changes", `Assoc [ (doc.uri, `List [ edit ]) ]) ]);
                         ]))
            | Drop_conjunct, ([] | _ :: _ :: _) | (Group_states | Merge_rules | Merge_states), _ ->
                None)
          rep.suggestions

let handle_request t meth params =
  match meth with
  | "initialize" -> (
      match t.phase with
      | Uninitialized ->
          t.phase <- Running;
          Ok initialize_result
      | Running | Shut_down -> Error (Jsonrpc.invalid_request, "initialize was already requested"))
  | "shutdown" ->
      t.phase <- Shut_down;
      Ok `Null
  | "textDocument/hover" ->
      with_doc t params ~empty:`Null (fun doc -> hover doc params)
      |> Result.map_error (fun m -> (Jsonrpc.invalid_params, m))
  | "textDocument/definition" ->
      with_doc t params ~empty:`Null (fun doc -> definition doc params)
      |> Result.map_error (fun m -> (Jsonrpc.invalid_params, m))
  | "textDocument/documentSymbol" ->
      with_doc t params ~empty:(`List []) (fun doc -> Ok (`List (document_symbols doc)))
      |> Result.map_error (fun m -> (Jsonrpc.invalid_params, m))
  | "textDocument/codeLens" ->
      with_doc t params ~empty:(`List []) (fun doc -> Ok (`List (code_lenses doc)))
      |> Result.map_error (fun m -> (Jsonrpc.invalid_params, m))
  | "textDocument/codeAction" ->
      with_doc t params ~empty:(`List []) (fun doc -> Ok (`List (code_actions doc)))
      |> Result.map_error (fun m -> (Jsonrpc.invalid_params, m))
  | _ -> Error (Jsonrpc.method_not_found, "method not found: " ^ meth)

let log_warning message =
  Jsonrpc.notification "window/logMessage"
    (`Assoc [ ("type", `Int 2); ("message", `String ("orthos: " ^ message)) ])

let handle_notification t ~now meth params =
  let outcome =
    match meth with
    | "exit" ->
        t.exit_code <- Some (match t.phase with Shut_down -> 0 | Uninitialized | Running -> 1);
        Ok []
    | _ when t.phase <> Running -> Ok []
    | "textDocument/didOpen" -> Result.map (fun () -> []) (open_doc t ~now params)
    | "textDocument/didChange" -> Result.map (fun () -> []) (change_doc t ~now params)
    | "textDocument/didSave" -> Result.map (fun () -> []) (save_doc t ~now params)
    | "textDocument/didClose" -> close_doc t params
    | _ -> Ok [] (* initialized, $/cancelRequest, and what we do not know *)
  in
  match outcome with
  | Ok messages -> messages
  | Error e -> [ log_warning (Printf.sprintf "ignored a malformed %s: %s" meth e) ]

let handle t ~now message =
  match Jsonrpc.classify message with
  | Invalid reply -> [ reply ]
  | Reply _ -> []
  | Notification { meth; params } -> handle_notification t ~now meth params
  | Request { id; meth; params } ->
      let reply =
        match t.phase with
        | Uninitialized when meth <> "initialize" ->
            Jsonrpc.error_response id server_not_initialized "the server is not initialized"
        | Shut_down ->
            Jsonrpc.error_response id Jsonrpc.invalid_request "the server is shutting down"
        | Uninitialized | Running -> (
            match handle_request t meth params with
            | Ok result -> Jsonrpc.response id result
            | Error (code, message) -> Jsonrpc.error_response id code message
            | exception e -> Jsonrpc.error_response id Jsonrpc.internal_error (Printexc.to_string e)
            )
      in
      [ reply ]

let handle_text t ~now text =
  match Jsonrpc.parse_text text with
  | Error reply -> [ reply ]
  | Ok message -> handle t ~now message

(* --- The loop --- *)

let serve ?debounce fd oc =
  let t = create ?debounce () in
  let reader = Transport.reader fd in
  let send = List.iter (Transport.write oc) in
  let ingest = function
    | Transport.Frame body -> send (handle_text t ~now:(Unix.gettimeofday ()) body)
    | Bad_frame reason -> send [ Jsonrpc.error_response `Null Jsonrpc.invalid_request reason ]
    | Idle | Closed -> ()
  in
  (* Everything the client has already sent, without waiting for more *)
  let rec drain () =
    match Transport.next reader ~timeout:(Some 0.) with
    | (Frame _ | Bad_frame _) as event ->
        ingest event;
        if t.exit_code = None then drain () else false
    | Idle -> true
    | Closed -> false
  in
  let run_due () =
    match take_due t ~now:(Unix.gettimeofday ()) with
    | None -> true
    | Some job ->
        let result = run_job job in
        (* input that arrived during the run may make its answer stale *)
        let open_input = drain () in
        send (finish t job result);
        open_input
  in
  let finished_code () =
    match t.exit_code with
    | Some c -> c
    | None -> ( match t.phase with Shut_down -> 0 | Uninitialized | Running -> 1)
  in
  let rec loop () =
    match t.exit_code with
    | Some code -> code
    | None -> (
        let timeout = Option.map (fun d -> max 0. (d -. Unix.gettimeofday ())) (next_due t) in
        match Transport.next reader ~timeout with
        | Closed -> finished_code ()
        | (Frame _ | Bad_frame _) as event ->
            ingest event;
            loop ()
        | Idle -> if run_due () then loop () else finished_code ())
  in
  loop ()
