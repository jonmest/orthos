(* Obligations (a resource a command acquires must be released before the
   lifecycle ends) and duplicate delivery (a duplicate of an at-least-once
   event must change nothing). *)

open Ears.Ast
open Ears.Finding
open Test_util

let parse_string s =
  match Ears.Parse.spec_of_string s with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

let show fs = String.concat "\n" (List.map format_finding fs)
let of_kind kind fs = List.filter (fun f -> f.kind = kind) fs

let the kind fs =
  match of_kind kind fs with
  | [ f ] -> f
  | found ->
      Alcotest.failf "expected one %s finding, got %d:\n%s" (string_of_kind kind)
        (List.length found) (show fs)

let none kind fs =
  match of_kind kind fs with
  | [] -> ()
  | found -> Alcotest.failf "expected no %s finding, got:\n%s" (string_of_kind kind) (show found)

let lint ?depth ?proof_timeout_ms src =
  Lint.Z3_check.lint ?depth ?proof_timeout_ms (parse_string src)

let findings ?depth src = (lint ?depth src).findings
let ids = Alcotest.(list string)

(* Each step of a finding's counterexample: the event and how it went *)
let path_of f =
  match f.counterexample with
  | Some path ->
      List.map (fun (s : step) -> s.event ^ " -> " ^ string_of_step_outcome s.outcome) path.steps
  | None -> Alcotest.failf "expected a counterexample:\n%s" (format_finding f)

let obligation_levels (r : Lint.Z3_check.result) =
  List.filter_map
    (fun e ->
      match e.subject with
      | Obligation resource -> Some (resource, string_of_level e.level)
      | Rule _ | Correlation _ -> None)
    (Option.value r.evidence ~default:[])

let levels = Alcotest.(list (pair string string))

(* --- Obligations --- *)

(* An order that reserves stock and locks SKUs; [rules] decide how it ends *)
let order ?(terminal = "terminal Done, Cancelled") ?(release = "Release releases stock")
    ?(extra_commands = "") rules =
  Printf.sprintf
    {|
domain Shop {
  entity Order { skus: Set<String> }
  states { Open, Reserved, Done, Cancelled }
  initial Open
  %s
  events { Reserve, Lock(sku: String), Ship, Cancel }
  commands {
    Hold acquires stock,
    LockSku(sku: String) acquires sku_lock,
    %s,
    Unlock(skus: Set<String>) releases all sku_lock,
    Deliver releases stock and all sku_lock%s
  }
}

[S-01] When Reserve occurs,
       if status == Open,
       the system shall transition to Reserved
       and emit Hold.
[S-02] When Lock(sku) occurs,
       if status == Reserved and not (sku in skus),
       the system shall stay
       and set skus = add(skus, sku)
       and emit LockSku(sku).
[S-03] When Ship occurs,
       if status == Reserved,
       the system shall transition to Done
       and emit Deliver.
%s|}
    terminal release extra_commands rules

let test_parse () =
  let spec =
    parse_string
      (order
         {|[S-04] When Cancel occurs, if status == Reserved, the system shall transition to Cancelled and emit Release, Unlock(skus).|})
  in
  Alcotest.check ids "resources" [ "stock"; "sku_lock" ] (resources spec);
  Alcotest.(check bool)
    "effects in order" true
    (effects_of spec "Deliver" = [ Release "stock"; Release_all "sku_lock" ]);
  Alcotest.(check bool) "no effects" true (effects_of spec "Lock" = []);
  let events =
    parse_string
      {|
domain D {
  entity E { n: Int }
  states { A }
  initial A
  events { Ping at-least-once, Pong(x: Int) at-least-once, Other }
  commands { C replies Ping acquires r releases r }
}
|}
  in
  Alcotest.check ids "at-least-once" [ "Ping"; "Pong" ] events.at_least_once;
  Alcotest.check ids "events keep their params" [ "x" ]
    (List.map fst (List.nth events.events 1).sig_params);
  Alcotest.(check bool)
    "replies and effects" true
    (replies_of events "C" = [ "Ping" ] && effects_of events "C" = [ Acquire "r"; Release "r" ])

let test_typecheck () =
  let fs src = Ears.Typecheck.check (parse_string src) in
  let unknown =
    the UnknownName
      (fs
         (order ~release:"Release releases stok"
            {|[S-04] When Cancel occurs, if status == Reserved, the system shall transition to Cancelled and emit Release.|}))
  in
  Alcotest.(check string)
    "release of nothing acquired"
    "command Release releases stok, which no command acquires (did you mean stock?)" unknown.message;
  let twice =
    the DuplicateDeclaration
      (fs
         (order ~release:"Release releases stock and all stock"
            {|[S-04] When Cancel occurs, if status == Reserved, the system shall transition to Cancelled and emit Release.|}))
  in
  Alcotest.(check string)
    "a resource named twice" "command Release names resource stock more than once" twice.message;
  let unchecked =
    fs
      (order ~terminal:""
         {|[S-04] When Cancel occurs, if status == Reserved, the system shall transition to Cancelled and emit Release, Unlock(skus).|})
  in
  let warnings =
    List.filter (fun f -> f.kind = Unused && contains "no terminal states" f.message) unchecked
  in
  Alcotest.(check int)
    "acquiring without terminal states warns, per command" 2 (List.length warnings);
  Alcotest.(check bool) "and is only a warning" false (has_errors unchecked)

let cancel_without_release =
  {|[S-04] When Cancel occurs, if status == Reserved, the system shall transition to Cancelled.|}

let test_leak () =
  let fs = findings (order cancel_without_release) in
  let leaks = of_kind LeakedObligation fs in
  Alcotest.(check int) "one leak per resource" 2 (List.length leaks);
  let stock = List.find (fun f -> contains "of stock" f.message) leaks in
  Alcotest.(check (option string)) "the terminal state" (Some "Cancelled") stock.about_state;
  Alcotest.check ids "the rule that ends it, then the acquirer" [ "S-04"; "S-01" ] stock.rule_ids;
  Alcotest.(check bool) "error" true (stock.severity = Error);
  Alcotest.check ids "the shortest path" [ "Reserve -> S-01"; "Cancel -> S-04" ] (path_of stock);
  Alcotest.(check bool)
    "names the acquiring command" true
    (contains "S-01 (Hold) acquired it" stock.message);
  let sku = List.find (fun f -> contains "of sku_lock" f.message) leaks in
  Alcotest.check ids "the lock leaks after a Lock"
    [ "Reserve -> S-01"; "Lock -> S-02"; "Cancel -> S-04" ]
    (path_of sku);
  Alcotest.check levels "violated"
    [ ("stock", "violated"); ("sku_lock", "violated") ]
    (obligation_levels (lint (order cancel_without_release)))

(* A Set passed whole to a command reads like the field *)
let test_collection_argument () =
  let f =
    the LeakedObligation
      (findings
         (order
            {|[S-04] When Cancel occurs, if status == Reserved, the system shall transition to Cancelled and emit Unlock(skus).|}))
  in
  match f.counterexample with
  | Some { steps = [ _; cancel ]; _ } ->
      Alcotest.(check string)
        "the set, not a solver term" "Unlock({})"
        (String.concat ", " (List.map string_of_emitted cancel.commands))
  | Some _ | None -> Alcotest.failf "expected a two-step path:\n%s" (format_finding f)

let compensated =
  {|[S-04] When Cancel occurs, if status == Reserved, the system shall transition to Cancelled and emit Release, Unlock(skus).|}

let test_released () =
  let r = lint (order compensated) in
  none LeakedObligation r.findings;
  none ReleaseWithoutAcquire r.findings;
  Alcotest.(check bool) "clean" false (has_errors r.findings);
  Alcotest.check levels "proved"
    [ ("stock", "proved"); ("sku_lock", "proved") ]
    (obligation_levels r);
  Alcotest.check levels "bounded without Spacer"
    [ ("stock", "bounded"); ("sku_lock", "bounded") ]
    (obligation_levels (lint ~proof_timeout_ms:0 (order compensated)))

(* A single release gives back one unit: two holds need two *)
let test_counts_units () =
  let src =
    {|
domain Pool {
  entity Pool { n: Int }
  states { Open, Closed }
  initial Open where n == 0
  terminal Closed
  events { Take, Close }
  commands { Grab acquires slot, Drop releases slot }
}

[P-01] When Take occurs,
       if status == Open and n < 2,
       the system shall stay
       and set n = n + 1
       and emit Grab.
[P-02] When Close occurs,
       if status == Open,
       the system shall transition to Closed
       and emit Drop.
|}
  in
  let leak = the LeakedObligation (findings src) in
  Alcotest.check ids "two takes, one drop"
    [ "Take -> P-01"; "Take -> P-01"; "Close -> P-02" ]
    (path_of leak);
  Alcotest.(check bool)
    "one unit left" true
    (contains "with 1 unit of slot still held" leak.message);
  Alcotest.(check bool)
    "one of two released" true
    (contains "released only 1 of the 2 units" leak.message);
  (* Dropping on a close without a take gives back nothing held *)
  let warning = the ReleaseWithoutAcquire (findings src) in
  Alcotest.check ids "close right away" [ "Close -> P-02" ] (path_of warning);
  Alcotest.check ids "the releasing rule" [ "P-02" ] warning.rule_ids;
  Alcotest.(check bool) "a warning" true (warning.severity = Warning)

let test_release_without_acquire () =
  let src =
    order
      {|[S-04] When Cancel occurs, if status == Reserved, the system shall transition to Cancelled and emit Release, Unlock(skus).
[S-05] When Cancel occurs, if status == Open, the system shall transition to Cancelled and emit Release.|}
  in
  let f = the ReleaseWithoutAcquire (findings src) in
  Alcotest.check ids "the rule" [ "S-05" ] f.rule_ids;
  Alcotest.check ids "nothing held yet" [ "Cancel -> S-05" ] (path_of f);
  (* Releasing all of nothing is fine *)
  let all =
    order
      {|[S-04] When Cancel occurs, if status == Reserved, the system shall transition to Cancelled and emit Release, Unlock(skus).
[S-05] When Cancel occurs, if status == Open, the system shall transition to Cancelled and emit Unlock(skus).|}
  in
  none ReleaseWithoutAcquire (findings all)

(* Only Spacer sees a leak beyond the depth; bounded model checking
   replays it *)
let test_leak_beyond_depth () =
  let src =
    {|
domain Slow {
  entity Slow { n: Int }
  states { Counting, Done }
  initial Counting where n == 0
  terminal Done
  events { Tick, Stop }
  commands { Grab acquires slot }
}

[L-01] When Tick occurs,
       if status == Counting,
       the system shall stay
       and set n = n + 1.
[L-02] When Stop occurs,
       if status == Counting and n >= 4,
       the system shall transition to Done
       and emit Grab.
|}
  in
  let r = lint ~depth:2 src in
  let f = the LeakedObligation r.findings in
  Alcotest.(check bool) "found by Spacer" true (contains "found by Spacer" f.message);
  Alcotest.(check int) "the whole path" 5 (List.length (path_of f));
  Alcotest.check levels "violated" [ ("slot", "violated") ] (obligation_levels r)

(* A stay in a terminal state may emit commands: acquiring there leaks *)
let test_acquire_in_terminal_state () =
  let src =
    order ~extra_commands:",\n    Ping acquires stock"
      {|[S-04] When Cancel occurs, if status == Reserved, the system shall transition to Cancelled and emit Release, Unlock(skus).
[S-05] When Reserve occurs, if status == Done, the system shall stay and emit Ping.|}
  in
  let f = the LeakedObligation (findings src) in
  Alcotest.check ids "a stay leaks" [ "S-05"; "S-01" ] f.rule_ids;
  Alcotest.(check (option string)) "in Done" (Some "Done") f.about_state

let test_report () =
  let spec_file = temp_spec (order compensated) in
  let code, out, _ = run [ "lint"; "--format"; "json"; spec_file ] in
  Alcotest.(check int) "exit 0" 0 code;
  let json = Yojson.Safe.from_string out in
  let open Yojson.Safe.Util in
  let obligations = json |> member "obligations" |> to_list in
  Alcotest.check ids "one entry per resource" [ "stock"; "sku_lock" ]
    (List.map (fun o -> o |> member "obligation" |> to_string) obligations);
  Alcotest.check ids "proved by Spacer" [ "spacer"; "spacer" ]
    (List.map (fun o -> o |> member "method" |> to_string) obligations);
  Alcotest.(check bool)
    "rules' evidence keeps its shape" true
    (List.for_all (fun e -> e |> member "rule" <> `Null) (json |> member "evidence" |> to_list));
  let _, _, text = run [ "lint"; spec_file ] in
  Alcotest.(check bool)
    "summary" true
    (contains "2 obligations proved for all reachable states (stock, sku_lock by Spacer)" text);
  let plain =
    temp_spec
      {|
domain D {
  entity E { n: Int }
  states { A, B }
  initial A
  terminal B
  events { Go }
  commands { C }
}
[D-01] When Go occurs, if status == A, the system shall transition to B and emit C.
|}
  in
  let _, out, _ = run [ "lint"; "--format"; "json"; plain ] in
  Alcotest.(check bool)
    "no obligations, no field" true
    (Yojson.Safe.from_string out |> member "obligations" = `Null)

(* A leak a change introduces weakens the spec, like a violated rule *)
let test_diff () =
  let t =
    Diff.compare ~depth:Smt.Bmc.default_depth ~proof_timeout_ms:Smt.Chc.default_timeout_ms
      ~proof_budget_ms:Lint.Z3_check.default_proof_budget_ms
      (parse_string (order compensated))
      (parse_string (order cancel_without_release))
  in
  Alcotest.check ids "weakened" [ "obligation stock"; "obligation sku_lock" ] (Diff.weakened t);
  let md = Reports.Diff_report.to_markdown ~old_file:"old.orthos" ~new_file:"new.orthos" t in
  Alcotest.(check bool) "in the evidence table" true (contains "| `obligation stock` |" md)

(* --- Duplicate delivery --- *)

let shop ?(marker = " at-least-once") rules =
  Printf.sprintf
    {|
domain Shop {
  entity Cart { skus: Set<String>, total: Int }
  states { Filling, Paid }
  initial Filling where total == 0
  terminal Paid
  events { Add(sku: String)%s, Pay(amount: Int) at-least-once }
  commands { Lock(sku: String), Charge(amount: Int) }
}

[C-01] When Pay(amount) occurs,
       if status == Filling and amount > 0,
       the system shall transition to Paid
       and set total = amount
       and emit Charge(amount).
%s|}
    marker rules

let adds_again =
  {|[C-02] When Add(sku) occurs,
       if status == Filling,
       the system shall stay
       and set skus = add(skus, sku)
       and emit Lock(sku).|}

let test_duplicate () =
  let f = the NonIdempotent (findings (shop adds_again)) in
  Alcotest.check ids "the rule" [ "C-02" ] f.rule_ids;
  Alcotest.(check bool) "an error" true (f.severity = Error);
  Alcotest.(check (option string)) "the event" (Some "Add") f.about_event;
  Alcotest.(check bool)
    "what the duplicate does" true
    (contains "fires C-02 again, which emits Lock again" f.message);
  Alcotest.check ids "the original and the duplicate" [ "Add -> C-02"; "Add -> C-02" ] (path_of f);
  match f.counterexample with
  | Some { steps = [ a; b ]; _ } ->
      Alcotest.(check bool) "same params" true (a.params = b.params);
      Alcotest.(check int) "the duplicate emits again" 1 (List.length b.commands)
  | Some _ | None -> Alcotest.fail "expected two steps"

let test_idempotent () =
  (* The guard excludes the rule's own post-state; the repeat is ignored *)
  let src =
    shop
      {|[C-02] When Add(sku) occurs,
       if status == Filling and not (sku in skus),
       the system shall stay
       and set skus = add(skus, sku)
       and emit Lock(sku).
[C-03] When Add(sku) occurs,
       if status == Filling and sku in skus,
       the system shall ignore because "the SKU is in the cart already".|}
  in
  none NonIdempotent (findings src);
  (* Not marked: duplicates are the shell's business *)
  none NonIdempotent (findings (shop ~marker:"" adds_again));
  (* A stay that sets what is already set and emits nothing changes nothing *)
  none NonIdempotent
    (findings
       (shop
          {|[C-02] When Add(sku) occurs,
       if status == Filling,
       the system shall stay
       and set skus = add(skus, sku).|}))

let test_duplicate_handled_by_another_rule () =
  let src =
    shop
      {|[C-02] When Add(sku) occurs,
       if status == Filling and not (sku in skus),
       the system shall stay
       and set skus = add(skus, sku).
[C-03] When Add(sku) occurs,
       if status == Filling and sku in skus,
       the system shall stay
       and set total = total + 1.|}
  in
  let fs = of_kind NonIdempotent (findings src) in
  let f = List.find (fun f -> f.rule_ids = [ "C-02"; "C-03" ]) fs in
  Alcotest.(check bool)
    "names the other rule" true
    (contains "is handled by C-03, which changes the state again" f.message);
  Alcotest.check ids "path" [ "Add -> C-02"; "Add -> C-03" ] (path_of f)

let test_duplicate_unreached () =
  (* The original fires only from a state no path reaches *)
  let src =
    {|
domain Gate {
  entity Gate { n: Int }
  states { Idle, Stuck }
  initial Idle where n == 0
  events { Bump at-least-once }
  commands { Ping }
}

[G-01] Every Gate shall have n >= 0.
[G-02] When Bump occurs,
       if status == Stuck,
       the system shall stay
       and emit Ping.
|}
  in
  let f = the NonIdempotent (findings src) in
  Alcotest.(check bool) "a warning" true (f.severity = Warning);
  Alcotest.(check bool) "no path" true (f.counterexample = None);
  Alcotest.(check bool)
    "says so" true
    (contains "only from states not reached within 8 steps" f.message)

let () =
  Alcotest.run "orthos obligations"
    [
      ( "obligations",
        [
          Alcotest.test_case "parse" `Quick test_parse;
          Alcotest.test_case "type check" `Quick test_typecheck;
          Alcotest.test_case "leak" `Quick test_leak;
          Alcotest.test_case "collection argument" `Quick test_collection_argument;
          Alcotest.test_case "released" `Quick test_released;
          Alcotest.test_case "counts units" `Quick test_counts_units;
          Alcotest.test_case "release without acquire" `Quick test_release_without_acquire;
          Alcotest.test_case "leak beyond the depth" `Quick test_leak_beyond_depth;
          Alcotest.test_case "acquire in a terminal state" `Quick test_acquire_in_terminal_state;
          Alcotest.test_case "report" `Quick test_report;
          Alcotest.test_case "diff" `Quick test_diff;
        ] );
      ( "duplicate delivery",
        [
          Alcotest.test_case "duplicate" `Quick test_duplicate;
          Alcotest.test_case "idempotent" `Quick test_idempotent;
          Alcotest.test_case "handled by another rule" `Quick test_duplicate_handled_by_another_rule;
          Alcotest.test_case "unreached" `Quick test_duplicate_unreached;
        ] );
    ]
