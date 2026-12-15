(* Drives `orthos lsp` over real stdio pipes *)

open Test_util

let ( // ) json key = Yojson.Safe.Util.member key json

(* --- A client --- *)

type client = {
  pid : int;
  to_server : out_channel;
  from_server : Langserver.Transport.reader;
  mutable next_id : int;
}

let start () =
  let in_r, in_w = Unix.pipe ~cloexec:true () and out_r, out_w = Unix.pipe ~cloexec:true () in
  let pid = Unix.create_process orthos [| orthos; "lsp" |] in_r out_w Unix.stderr in
  Unix.close in_r;
  Unix.close out_w;
  {
    pid;
    to_server = Unix.out_channel_of_descr in_w;
    from_server = Langserver.Transport.reader out_r;
    next_id = 1;
  }

let send_raw c s =
  output_string c.to_server s;
  flush c.to_server

let send c json = Langserver.Transport.write c.to_server json

let recv c =
  match Langserver.Transport.next c.from_server ~timeout:(Some 120.) with
  | Frame body -> Yojson.Safe.from_string body
  | Bad_frame r -> Alcotest.failf "the server sent a bad frame: %s" r
  | Idle -> Alcotest.fail "timed out waiting for the server"
  | Closed -> Alcotest.fail "the server closed its output"

(* Skip messages until one satisfies [p] *)
let rec recv_until c p =
  let m = recv c in
  if p m then m else recv_until c p

let request c meth params =
  let id = c.next_id in
  c.next_id <- id + 1;
  send c
    (`Assoc
       [ ("jsonrpc", `String "2.0"); ("id", `Int id); ("method", `String meth); ("params", params) ]);
  recv_until c (fun m -> m // "id" = `Int id)

let notify c meth params = send c (Jsonrpc.notification meth params)

let finish c =
  Out_channel.close c.to_server;
  let _, status = Unix.waitpid [] c.pid in
  match status with Unix.WEXITED n -> n | Unix.WSIGNALED n | Unix.WSTOPPED n -> 128 + n

let initialize c =
  request c "initialize"
    (`Assoc [ ("processId", `Null); ("rootUri", `Null); ("capabilities", `Assoc []) ])
  |> fun r ->
  notify c "initialized" (`Assoc []);
  r

let uri = "file:///tmp/orthos-lsp-test/door.orthos"

let open_doc ?(uri = uri) ?(version = 1) c text =
  notify c "textDocument/didOpen"
    (`Assoc
       [
         ( "textDocument",
           `Assoc
             [
               ("uri", `String uri);
               ("languageId", `String "ears");
               ("version", `Int version);
               ("text", `String text);
             ] );
       ])

let diagnostics_message c =
  recv_until c (fun m -> m // "method" = `String "textDocument/publishDiagnostics")

let diagnostics c = diagnostics_message c // "params" // "diagnostics" |> Yojson.Safe.Util.to_list

let at_position ?(uri = uri) meth c line character =
  request c meth
    (`Assoc
       [
         ("textDocument", `Assoc [ ("uri", `String uri) ]);
         ("position", `Assoc [ ("line", `Int line); ("character", `Int character) ]);
       ])

let door_spec ~target =
  Printf.sprintf
    {|domain Door {
  entity Door {
    opens: Int
  }
  states { Closed, Open }
  initial Closed where opens == 0
  events {
    Push,
    Pull
  }
  commands { Ring }
}

[DOOR-01] Every Door shall have opens >= 0.
[DOOR-02] While in Open, Door shall have opens > 0.
[DOOR-03] When Push() occurs,
          if status == Closed,
          the system shall transition to Open
          and set opens = opens + 1
          and emit Ring.
[DOOR-04] When Pull() occurs,
          if status == Open,
          the system shall transition to %s.
|}
    target

(* 0-based (line, column) of the first [needle] after the first [after] *)
let position_of ?(after = "") text needle =
  let from = if after = "" then 0 else index_of after text in
  let off = from + index_of needle (String.sub text from (String.length text - from)) in
  let line = ref 0 and bol = ref 0 in
  String.iteri
    (fun i c ->
      if i < off && c = '\n' then (
        incr line;
        bol := i + 1))
    text;
  (!line, off - !bol)

let string_member json key = Yojson.Safe.Util.to_string (json // key)
let error_code reply = Yojson.Safe.Util.to_int (reply // "error" // "code")

(* --- Tests --- *)

let test_initialize () =
  let c = start () in
  let reply = request c "textDocument/hover" (`Assoc []) in
  Alcotest.(check int) "requests before initialize are refused" (-32002) (error_code reply);
  let reply = initialize c in
  let caps = reply // "result" // "capabilities" in
  Alcotest.(check bool) "hover" true (caps // "hoverProvider" = `Bool true);
  Alcotest.(check bool) "definition" true (caps // "definitionProvider" = `Bool true);
  Alcotest.(check bool) "symbols" true (caps // "documentSymbolProvider" = `Bool true);
  Alcotest.(check int)
    "full sync" 1
    (Yojson.Safe.Util.to_int (caps // "textDocumentSync" // "change"));
  Alcotest.(check string) "name" "orthos" (string_member (reply // "result" // "serverInfo") "name");
  let reply = request c "shutdown" `Null in
  Alcotest.(check bool)
    "shutdown result" true
    (reply // "result" = `Null && reply // "error" = `Null);
  notify c "exit" `Null;
  Alcotest.(check int) "exit after shutdown" 0 (finish c)

let test_exit_without_shutdown () =
  let c = start () in
  ignore (initialize c);
  notify c "exit" `Null;
  Alcotest.(check int) "exit without shutdown" 1 (finish c)

let check_unknown_name_diagnostic c bad =
  let ds = diagnostics c in
  let d =
    match List.find_opt (fun d -> string_member d "code" = "unknown-name") ds with
    | Some d -> d
    | None -> Alcotest.fail "no unknown-name diagnostic"
  in
  let line, _ = position_of bad "[DOOR-04]" in
  Alcotest.(check int)
    "on the rule's line" line
    (Yojson.Safe.Util.to_int (d // "range" // "start" // "line"));
  Alcotest.(check int) "an error" 1 (Yojson.Safe.Util.to_int (d // "severity"));
  Alcotest.(check string) "source" "orthos" (string_member d "source");
  Alcotest.(check bool)
    "the message names the rule and the state" true
    (contains "DOOR-04" (string_member d "message") && contains "Gone" (string_member d "message"))

let check_fix_clears_diagnostics c good =
  (* fix the spec: the diagnostics clear, after the debounce *)
  notify c "textDocument/didChange"
    (`Assoc
       [
         ("textDocument", `Assoc [ ("uri", `String uri); ("version", `Int 2) ]);
         ("contentChanges", `List [ `Assoc [ ("text", `String good) ] ]);
       ]);
  let msg = diagnostics_message c in
  Alcotest.(check int)
    "the run is for the new version" 2
    (Yojson.Safe.Util.to_int (msg // "params" // "version"));
  let errors =
    msg // "params" // "diagnostics"
    |> Yojson.Safe.Util.to_list
    |> List.filter (fun d -> d // "severity" = `Int 1)
  in
  Alcotest.(check int) "no errors in the fixed spec" 0 (List.length errors)

let check_hover c good =
  (* hover on a rule ID: its text and its evidence level *)
  let line, col = position_of good "DOOR-01" in
  let hover = at_position "textDocument/hover" c line (col + 2) in
  let text = string_member (hover // "result" // "contents") "value" in
  Alcotest.(check bool) "rule text" true (contains "Every Door shall have opens >= 0" text);
  Alcotest.(check bool)
    "evidence level" true
    (contains "evidence: **proved" text || contains "evidence: **bounded" text);
  (* hover on a state *)
  let line, col = position_of ~after:"[DOOR-02]" good "Open" in
  let hover = at_position "textDocument/hover" c line col in
  let text = string_member (hover // "result" // "contents") "value" in
  Alcotest.(check bool) "state declaration" true (contains "state declared on line 5" text)

let check_definitions c good =
  (* definition of a state *)
  let line, col = position_of ~after:"[DOOR-03]" good "Open" in
  let def = at_position "textDocument/definition" c line col in
  let locs = Yojson.Safe.Util.to_list (def // "result") in
  Alcotest.(check int) "one definition" 1 (List.length locs);
  let loc = List.hd locs in
  let dline, dcol = position_of good "Open }" in
  Alcotest.(check string) "same document" uri (string_member loc "uri");
  Alcotest.(check int)
    "declaration line" dline
    (Yojson.Safe.Util.to_int (loc // "range" // "start" // "line"));
  Alcotest.(check int)
    "declaration column" dcol
    (Yojson.Safe.Util.to_int (loc // "range" // "start" // "character"));
  (* definition of an event from a rule *)
  let line, col = position_of ~after:"[DOOR-03]" good "Push" in
  let def = at_position "textDocument/definition" c line col in
  let loc = List.hd (Yojson.Safe.Util.to_list (def // "result")) in
  let dline, _ = position_of good "Push," in
  Alcotest.(check int)
    "event declaration line" dline
    (Yojson.Safe.Util.to_int (loc // "range" // "start" // "line"));
  (* a rule ID refers to its definition *)
  let def = at_position "textDocument/definition" c 0 0 in
  Alcotest.(check bool) "nothing on a keyword" true (def // "result" = `Null)

let check_symbols_and_lenses c =
  (* document symbols *)
  let symbols =
    request c "textDocument/documentSymbol"
      (`Assoc [ ("textDocument", `Assoc [ ("uri", `String uri) ]) ])
    // "result"
    |> Yojson.Safe.Util.to_list
  in
  let names = List.map (fun s -> string_member s "name") symbols in
  List.iter
    (fun n -> Alcotest.(check bool) ("symbol " ^ n) true (List.mem n names))
    [ "Closed"; "Open"; "Push"; "Pull"; "Ring"; "DOOR-01"; "DOOR-04" ];
  (* code lens on the safety rules *)
  let lenses =
    request c "textDocument/codeLens" (`Assoc [ ("textDocument", `Assoc [ ("uri", `String uri) ]) ])
    // "result"
    |> Yojson.Safe.Util.to_list
  in
  Alcotest.(check bool) "a lens per safety rule" true (List.length lenses >= 2);
  let titles = List.map (fun l -> string_member (l // "command") "title") lenses in
  Alcotest.(check bool)
    "lens titles show evidence" true
    (List.for_all
       (fun t -> contains "proved" t || contains "bounded" t || contains "violated" t)
       titles)

let test_diagnostics_hover_definition () =
  let c = start () in
  ignore (initialize c);
  let bad = door_spec ~target:"Gone" in
  open_doc c bad;
  check_unknown_name_diagnostic c bad;
  let good = door_spec ~target:"Closed" in
  check_fix_clears_diagnostics c good;
  check_hover c good;
  check_definitions c good;
  check_symbols_and_lenses c;
  (* closing clears the diagnostics *)
  notify c "textDocument/didClose" (`Assoc [ ("textDocument", `Assoc [ ("uri", `String uri) ]) ]);
  Alcotest.(check int) "cleared on close" 0 (List.length (diagnostics c));
  ignore (request c "shutdown" `Null);
  notify c "exit" `Null;
  Alcotest.(check int) "exit status" 0 (finish c)

let test_syntax_error () =
  let c = start () in
  ignore (initialize c);
  open_doc c "domain Door {\n  entity Door { x: Int\n";
  let ds = diagnostics c in
  Alcotest.(check bool)
    "a syntax-error diagnostic" true
    (List.exists (fun d -> string_member d "code" = "syntax-error") ds);
  ignore (request c "shutdown" `Null);
  notify c "exit" `Null;
  ignore (finish c)

(* Vacuity findings are diagnostics like any other: warnings on the rule *)
let test_vacuity_diagnostics () =
  let c = start () in
  ignore (initialize c);
  let spec =
    {|domain Latch {
  entity Latch { opens: Int, locked: Bool }
  states { Closed, Open }
  initial Closed where opens == 0 and not locked
  events { Push, Pull, Lock }
  commands { Ring }
}

[L-01] Every Latch shall have opens >= 0.
[L-02] When Push occurs, if status == Closed and not locked,
       the system shall transition to Open and set opens = opens + 1.
[L-03] When Push occurs, if status == Closed and locked and opens > 0,
       the system shall transition to Open and emit Ring.
[L-04] When Pull occurs, if status == Open,
       the system shall transition to Closed.
[L-05] When Pull occurs, if status == Open and opens > 0,
       the system shall transition to Closed.
[L-06] When Lock occurs, if status == Closed and opens == 0,
       the system shall stay and set locked = true.
[L-07] After Ring is emitted, the system shall never enter Open.
|}
  in
  open_doc c spec;
  let ds = diagnostics c in
  let find code =
    match List.find_opt (fun d -> string_member d "code" = code) ds with
    | Some d -> d
    | None ->
        Alcotest.failf "no %s diagnostic in %s" code
          (String.concat "; " (List.map (fun d -> string_member d "code") ds))
  in
  let check_on code rule =
    let d = find code in
    let line, _ = position_of spec rule in
    Alcotest.(check int)
      (code ^ " on its rule's line") line
      (Yojson.Safe.Util.to_int (d // "range" // "start" // "line"));
    Alcotest.(check int) (code ^ " is a warning") 2 (Yojson.Safe.Util.to_int (d // "severity"));
    let id = String.sub rule 1 (String.length rule - 2) in
    Alcotest.(check bool) (code ^ " names the rule") true (contains id (string_member d "message"))
  in
  (* a latch is locked only before it was ever opened *)
  check_on "vacuous-rule" "[L-03]";
  check_on "vacuous-temporal" "[L-07]";
  check_on "redundant-rule" "[L-05]";
  ignore (request c "shutdown" `Null);
  notify c "exit" `Null;
  ignore (finish c)

let test_finding_kind_hover () =
  let c = start () in
  ignore (initialize c);
  let text = "// see dead-transition for details\n" in
  open_doc c text;
  ignore (diagnostics c);
  let hover = at_position "textDocument/hover" c 0 12 in
  let value = string_member (hover // "result" // "contents") "value" in
  let e = Ears.Finding.explanation DeadTransition in
  Alcotest.(check bool) "the explanation" true (contains e.meaning value);
  ignore (request c "shutdown" `Null);
  notify c "exit" `Null;
  ignore (finish c)

(* A spec that imports a definitions file: no errors, and hover and
   definition reach the qualified names in that file, the constants and
   the configuration values *)
let compat_definitions =
  {|definitions {
  const MIN_MAJOR: Int = 1
  define fits(c: Int, lo: Int, hi: Int) = c >= MIN_MAJOR and lo <= c and c <= hi
}
|}

let canary_spec =
  {|import "./compat.orthos" as compat

domain Canary {
  const MAX_MS: Int = 600000
  config floor_ms: Int where floor_ms >= 0
  entity Build { contract: Int, lo: Int, hi: Int }
  states { Dark, Canary { min_ms: Int } }
  initial Dark where lo <= hi
  events { Start(c: Int, min: Int), Stop }
  commands { }
}

[CAN-01] While in Canary, Build shall have min_ms >= floor_ms.
[CAN-02] When Start(c, min) occurs,
         if status == Dark and compat::fits(c, lo, hi) and min >= floor_ms and min <= MAX_MS,
         the system shall transition to Canary and set contract = c, min_ms = min.
[CAN-03] When Stop occurs, if status == Canary, the system shall transition to Dark.
|}

let test_qualified_names () =
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "orthos-lsp-%d" (Unix.getpid ()))
  in
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  let compat = Filename.concat dir "compat.orthos" in
  Out_channel.with_open_text compat (fun oc -> output_string oc compat_definitions);
  let uri = "file://" ^ Filename.concat dir "canary.orthos" in
  let c = start () in
  ignore (initialize c);
  open_doc ~uri c canary_spec;
  let errors = List.filter (fun d -> d // "severity" = `Int 1) (diagnostics c) in
  Alcotest.(check (list string))
    "no errors" []
    (List.map (fun d -> string_member d "message") errors);
  let hover_at ?after needle =
    let line, col = position_of ?after canary_spec needle in
    let hover = at_position ~uri "textDocument/hover" c line col in
    string_member (hover // "result" // "contents") "value"
  in
  let text = hover_at ~after:"[CAN-02]" "fits" in
  Alcotest.(check bool) "the shared predicate" true (contains "define fits(c: Int" text);
  Alcotest.(check bool) "where it is declared" true (contains "predicate of `compat`" text);
  let line, col = position_of ~after:"[CAN-02]" canary_spec "fits" in
  let def = at_position ~uri "textDocument/definition" c line col in
  let loc = List.hd (Yojson.Safe.Util.to_list (def // "result")) in
  Alcotest.(check bool)
    "in the definitions file" true
    (Filename.check_suffix (string_member loc "uri") "/compat.orthos");
  Alcotest.(check int)
    "on its line" 2
    (Yojson.Safe.Util.to_int (loc // "range" // "start" // "line"));
  let text = hover_at ~after:"[CAN-01]" "floor_ms" in
  Alcotest.(check bool)
    "a configuration value" true
    (contains "config floor_ms: Int where floor_ms >= 0" text && contains "configuration value" text);
  let text = hover_at ~after:"[CAN-02]" "MAX_MS" in
  Alcotest.(check bool) "a constant" true (contains "const MAX_MS: Int = 600000" text);
  ignore (request c "shutdown" `Null);
  notify c "exit" `Null;
  ignore (finish c);
  Sys.remove compat

let test_malformed () =
  let c = start () in
  ignore (initialize c);
  let frame body = Printf.sprintf "Content-Length: %d\r\n\r\n%s" (String.length body) body in
  send_raw c (frame "{not json");
  Alcotest.(check int) "bad JSON" (-32700) (error_code (recv c));
  send_raw c (frame "[1,2]");
  Alcotest.(check int) "not an object" (-32600) (error_code (recv c));
  send_raw c (frame {|{"jsonrpc":"2.0","id":7,"method":"nope/nothing"}|});
  let reply = recv c in
  Alcotest.(check int) "unknown method" (-32601) (error_code reply);
  Alcotest.(check bool) "keeps the id" true (reply // "id" = `Int 7);
  send_raw c (frame {|{"id":8,"method":"shutdownish"}|});
  Alcotest.(check int) "no jsonrpc member" (-32600) (error_code (recv c));
  let reply =
    request c "textDocument/hover" (`Assoc [ ("textDocument", `Assoc [ ("uri", `String uri) ]) ])
  in
  Alcotest.(check int)
    "missing position on an unknown document is not an error" 0
    (match reply // "error" with `Null -> 0 | _ -> 1);
  open_doc c (door_spec ~target:"Closed");
  ignore (diagnostics c);
  let reply =
    request c "textDocument/hover" (`Assoc [ ("textDocument", `Assoc [ ("uri", `String uri) ]) ])
  in
  Alcotest.(check int) "missing position" (-32602) (error_code reply);
  let reply = request c "textDocument/definition" (`Assoc [ ("position", `Assoc []) ]) in
  Alcotest.(check int) "missing document" (-32602) (error_code reply);
  (* a header without Content-Length is reported, and the stream recovers *)
  send_raw c "X-Nonsense: 1\r\n\r\n";
  Alcotest.(check int) "missing Content-Length" (-32600) (error_code (recv c));
  send_raw c "Content-Length: abc\r\n\r\n";
  Alcotest.(check int) "invalid Content-Length" (-32600) (error_code (recv c));
  let reply =
    request c "textDocument/documentSymbol"
      (`Assoc [ ("textDocument", `Assoc [ ("uri", `String uri) ]) ])
  in
  Alcotest.(check bool) "still serving" true (reply // "result" <> `Null);
  (* a malformed notification is logged, not fatal *)
  notify c "textDocument/didChange" (`Assoc [ ("textDocument", `Assoc []) ]);
  let log = recv_until c (fun m -> m // "method" = `String "window/logMessage") in
  Alcotest.(check bool)
    "logged" true
    (contains "malformed" (string_member (log // "params") "message"));
  (* after shutdown, requests are refused *)
  ignore (request c "shutdown" `Null);
  let reply =
    request c "textDocument/documentSymbol"
      (`Assoc [ ("textDocument", `Assoc [ ("uri", `String uri) ]) ])
  in
  Alcotest.(check int) "after shutdown" (-32600) (error_code reply);
  notify c "exit" `Null;
  Alcotest.(check int) "exit status" 0 (finish c)

(* A system file: findings from the system's lint, a symbol per rule and
   invariant, and a lens with each invariant's evidence. Its member specs
   are read next to it, from disk *)
let test_system_session () =
  let path = Unix.realpath "../examples/refunds/refunds.system" in
  let uri = "file://" ^ path in
  let text = In_channel.with_open_bin path In_channel.input_all in
  let c = start () in
  ignore (initialize c);
  open_doc ~uri c text;
  Alcotest.(check (list string))
    "no diagnostics" []
    (List.map (fun d -> string_member d "message") (diagnostics c));
  let doc = `Assoc [ ("textDocument", `Assoc [ ("uri", `String uri) ]) ] in
  let names =
    request c "textDocument/documentSymbol" doc // "result"
    |> Yojson.Safe.Util.to_list
    |> List.map (fun s -> string_member s "name")
  in
  List.iter
    (fun n -> Alcotest.(check bool) ("symbol " ^ n) true (List.mem n names))
    [ "PS-10"; "PS-20"; "PS-90"; "PS-93" ];
  let titles =
    request c "textDocument/codeLens" doc // "result"
    |> Yojson.Safe.Util.to_list
    |> List.map (fun l -> string_member (l // "command") "title")
  in
  Alcotest.(check bool) "a lens per invariant" true (List.length titles >= 4);
  Alcotest.(check bool) "proved" true (List.for_all (fun t -> contains "proved" t) titles);
  (* A broken invariant is a diagnostic on its line *)
  let broken = text ^ "\n[PS-99] Every p in payments shall have p.refunded == 0.\n" in
  notify c "textDocument/didChange"
    (`Assoc
       [
         ("textDocument", `Assoc [ ("uri", `String uri); ("version", `Int 2) ]);
         ("contentChanges", `List [ `Assoc [ ("text", `String broken) ] ]);
       ]);
  let messages = List.map (fun d -> string_member d "message") (diagnostics c) in
  Alcotest.(check bool)
    "the violation" true
    (List.exists (fun m -> contains "PS-99" m || contains "breaks" m) messages);
  ignore (request c "shutdown" `Null);
  notify c "exit" `Null;
  ignore (finish c)

(* The debounce and staleness logic, without a process *)
let test_debounce () =
  let t = Langserver.Server.create ~debounce:0.5 () in
  let say json = Langserver.Server.handle_text t ~now:0. (Yojson.Safe.to_string json) in
  ignore
    (say
       (`Assoc
          [
            ("jsonrpc", `String "2.0");
            ("id", `Int 1);
            ("method", `String "initialize");
            ("params", `Assoc []);
          ]));
  let change version text =
    say
      (`Assoc
         [
           ("jsonrpc", `String "2.0");
           ("method", `String "textDocument/didChange");
           ( "params",
             `Assoc
               [
                 ("textDocument", `Assoc [ ("uri", `String uri); ("version", `Int version) ]);
                 ("contentChanges", `List [ `Assoc [ ("text", `String text) ] ]);
               ] );
         ])
  in
  ignore
    (say
       (`Assoc
          [
            ("jsonrpc", `String "2.0");
            ("method", `String "textDocument/didOpen");
            ( "params",
              `Assoc
                [
                  ( "textDocument",
                    `Assoc
                      [ ("uri", `String uri); ("version", `Int 1); ("text", `String "domain X {") ]
                  );
                ] );
          ]));
  Alcotest.(check bool) "open is due at once" true (Langserver.Server.take_due t ~now:0. <> None);
  Alcotest.(check bool) "and only once" true (Langserver.Server.take_due t ~now:0. = None);
  ignore (change 2 "domain Y {");
  Alcotest.(check bool) "a change waits" true (Langserver.Server.take_due t ~now:0.1 = None);
  ignore (change 3 "domain Z {");
  Alcotest.(check (option (float 0.001))) "the deadline" (Some 0.5) (Langserver.Server.next_due t);
  match Langserver.Server.take_due t ~now:0.6 with
  | None -> Alcotest.fail "a change is due after the idle period"
  | Some job ->
      let result = Langserver.Server.run_job job in
      ignore (change 4 "domain W {");
      Alcotest.(check int)
        "a stale run publishes nothing" 0
        (List.length (Langserver.Server.finish t job result))

(* A system file gets the system checks, with its members read from disk *)
let test_system_file () =
  let path = "../examples/refunds/refunds.system" in
  let text = In_channel.with_open_bin path In_channel.input_all in
  let r = Langserver.Analyze.run ~path text in
  Alcotest.(check (list string)) "no findings" [] (List.map Ears.Finding.format_finding r.findings);
  Alcotest.(check bool)
    "evidence for PS-92" true
    (List.exists
       (fun (e : Ears.Finding.evidence) -> e.subject = Rule "PS-92")
       (Option.value r.evidence ~default:[]));
  let bad =
    Test_util.(String.sub text 0 (index_of "[PS-90]" text))
    ^ "[PS-90] Every r in refunds shall have payments[\"x\"].captured >= 0.\n"
  in
  let r = Langserver.Analyze.run ~path bad in
  match r.findings with
  | [ f ] ->
      Alcotest.(check string) "kind" "system-shape" (Ears.Finding.string_of_kind f.kind);
      Alcotest.(check bool) "on its line" true (f.line <> None)
  | fs ->
      Alcotest.failf "expected one system-shape finding:\n%s"
        (String.concat "\n" (List.map Ears.Finding.format_finding fs))

let tests =
  [
    ("initialize and shutdown", `Quick, test_initialize);
    ("exit without shutdown", `Quick, test_exit_without_shutdown);
    ("diagnostics, hover, definition, symbols", `Slow, test_diagnostics_hover_definition);
    ("syntax errors", `Quick, test_syntax_error);
    ("hover on a finding kind", `Quick, test_finding_kind_hover);
    ("vacuity diagnostics", `Quick, test_vacuity_diagnostics);
    ("qualified names, constants, configuration", `Slow, test_qualified_names);
    ("malformed input", `Slow, test_malformed);
    ("debounce and stale runs", `Quick, test_debounce);
    ("system files", `Slow, test_system_file);
    ("a system file in a session", `Slow, test_system_session);
  ]

let () = Alcotest.run "lsp" [ ("lsp", tests) ]
