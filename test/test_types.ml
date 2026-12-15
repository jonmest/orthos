(* Range types (LANG-02) and named types (LANG-03): [type Percent = Int in
   0..100] and [type OrderId = String]. Named types do not mix with each
   other or with plain values of their base; a value a rule makes of a
   range type must be in range (range-violation, with the path), and every
   check may assume the range of a stored field, an event param or a
   configuration value. Trace replay, diff and migrations know the
   ranges too. The generated code is compiled and run by the compile
   harness (test/compile/paths/meter.orthos and its checks). *)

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

let errors fs = List.filter (fun f -> f.severity = Error) fs
let lint src = (Lint.Z3_check.lint (parse_string src)).findings

(* A meter: a percentage that grows by steps up to a cap, a hit count, and
   the ids of the order and its owner. [types] declares the types, [bump]
   is the guard of the Bump that grows the percentage. *)
let meter
    ?(types =
      {|  type Percent = Int in 0..100
  type Count = Int in 0..
  type OrderId = String
  type UserId = String|})
    ?(bump = "status == Active and pct + by <= cap") ?(extra = "") () =
  Printf.sprintf
    {|domain Meter {
%s
  config cap: Percent
  entity Meter { pct: Percent, hits: Count, order: OrderId, owner: UserId }
  states { Idle, Active, Closed }
  initial Idle where pct == 0 and hits == 0
  terminal Closed
  events { Open(order: OrderId, owner: UserId), Bump(by: Percent), Close }
  commands { Report(order: OrderId, pct: Percent, hits: Count) }
}

[M-01] When Open(order, owner) occurs, if status == Idle,
       the system shall transition to Active and set order = order, owner = owner.
[M-02] When Bump(by) occurs, if %s,
       the system shall stay and set pct = pct + by, hits = hits + 1
       and emit Report(order, pct + by, hits + 1).
[M-03] When Bump(by) occurs, if status == Active and not (%s),
       the system shall reject with "over the cap".
[M-04] When Close occurs, if status == Active,
       the system shall transition to Closed and emit Report(order, pct, hits).
%s|}
    types bump bump extra

(* --- Type checking --- *)

let typecheck src = Ears.Typecheck.check (parse_string src)

let mismatch what expected src =
  let fs = List.filter (fun f -> f.severity = Error) (typecheck src) in
  match fs with
  | [ f ] when contains expected f.message -> ()
  | _ -> Alcotest.failf "%s: expected one error containing %S, got:\n%s" what expected (show fs)

let test_declarations () =
  none TypeMismatch (typecheck (meter ()));
  Alcotest.(check (list string))
    "no finding" []
    (List.map format_finding (errors (typecheck (meter ()))));
  let with_types types =
    meter
      ~types:(types ^ "\n  type Count = Int in 0..\n  type OrderId = String\n  type UserId = String")
      ()
  in
  mismatch "empty range" "empty" (with_types "  type Percent = Int in 100..0");
  mismatch "a ranged String" "String"
    (meter
       ~types:
         "  type Percent = Int in 0..100\n\
         \  type Count = Int in 0..\n\
         \  type OrderId = String in 0..9\n\
         \  type UserId = String"
       ());
  mismatch "a duplicate" "Percent"
    (with_types "  type Percent = Int in 0..100\n  type Percent = Int in 0..10");
  mismatch "a range type in a Set" "not of a collection"
    (meter ~extra:"" ()
    |> Str.global_replace
         (Str.regexp_string "owner: UserId }")
         "owner: UserId, seen: Set<Percent> }")

let test_mixing () =
  (* Two id types never mix: not in an update, a comparison or an argument *)
  mismatch "an update" "OrderId"
    (meter ()
    |> Str.global_replace
         (Str.regexp_string "set order = order, owner = owner")
         "set order = owner, owner = owner");
  mismatch "a comparison" "UserId"
    (meter ~extra:"[M-05] Every Meter shall have order != owner.\n" ());
  mismatch "an argument" "Report"
    (meter ()
    |> Str.global_replace
         (Str.regexp_string "emit Report(order, pct, hits)")
         "emit Report(owner, pct, hits)");
  (* Nor two Int types in arithmetic, nor a named type with a plain Int *)
  mismatch "arithmetic" "mixes Percent and Count"
    (meter ()
    |> Str.global_replace
         (Str.regexp_string "set pct = pct + by, hits = hits + 1")
         "set pct = pct + hits, hits = hits + 1");
  mismatch "a plain Int" "Int"
    (meter
       ~types:
         "  type Percent = Int in 0..100\n\
         \  type Count = Int in 0..\n\
         \  type OrderId = String\n\
         \  type UserId = String"
       ~extra:
         "[M-05] When Close occurs, if status == Idle, the system shall stay and set pct = plain.\n"
       ()
    |> Str.global_replace (Str.regexp_string "entity Meter { pct") "entity Meter { plain: Int, pct"
    |> Str.global_replace
         (Str.regexp_string "initial Idle where pct == 0")
         "initial Idle where plain == 0 and pct == 0");
  (* A literal is a value of any type of its base *)
  none TypeMismatch
    (typecheck (meter ~extra:"[M-05] Every Meter shall have order != \"\" or pct <= 100.\n" ()))

(* --- Lint --- *)

(* Without the guard on the cap, Bump can push pct past 100: an error
   with a path, for the field and for the command argument *)
let test_range_violation () =
  let fs = lint (meter ~bump:"status == Active" ()) in
  let violations = of_kind RangeViolation fs in
  Alcotest.(check int) "the field and the argument" 2 (List.length violations);
  List.iter
    (fun f ->
      Alcotest.(check bool) "an error" true (f.severity = Error);
      Alcotest.(check (list string)) "the rule" [ "M-02" ] f.rule_ids;
      Alcotest.(check bool)
        ("the range: " ^ f.message) true
        (contains "outside Percent (0..100)" f.message);
      match f.counterexample with
      | Some path ->
          let last = List.nth path.steps (List.length path.steps - 1) in
          Alcotest.(check string) "the last step bumps" "Bump" last.event
      | None -> Alcotest.failf "expected a path:\n%s" (format_finding f))
    violations;
  Alcotest.(check bool)
    "names the field" true
    (List.exists (fun f -> contains "pct = `pct + by`" f.message) violations);
  Alcotest.(check bool)
    "names the argument" true
    (List.exists (fun f -> contains "Report(pct)" f.message) violations);
  (* With the guard, every value is in range *)
  Alcotest.(check (list string)) "clean" [] (List.map format_finding (errors (lint (meter ()))))

(* The ranges are assumptions of every check: hits + 1 is a Count because
   hits is one, pct + by is non-negative because both are. The same
   invariant over plain Ints is broken. *)
let test_stored_bounds () =
  let invariant = "[M-05] Every Meter shall have pct >= 0 and hits >= 0.\n" in
  let r = Lint.Z3_check.lint (parse_string (meter ~extra:invariant ())) in
  none InvariantViolation r.findings;
  none RangeViolation r.findings;
  let level =
    List.find_map
      (fun (e : evidence) ->
        match e.subject with
        | Rule "M-05" -> Some (string_of_level e.level)
        | Rule _ | Obligation _ | Correlation _ -> None)
      (Option.value r.evidence ~default:[])
  in
  Alcotest.(check (option string)) "proved" (Some "proved") level;
  let plain =
    meter ~extra:invariant
      ~types:
        "  type Percent = Int\n  type Count = Int\n  type OrderId = String\n  type UserId = String"
      ()
  in
  ignore (the InvariantViolation (lint plain))

(* --- Trace replay --- *)

let gauge =
  {|domain Gauge {
  type Level = Int in 0..10
  type Tag = String
  entity Gauge { level: Level, tag: Tag }
  states { On }
  initial On where level == 0
  events { Put(reading: Level, tag: Tag) }
  commands { }
}
[G-01] When Put(reading, tag) occurs, the system shall stay and set level = reading, tag = tag.
|}

(* A trace whose state holds a value outside its type's range is refused *)
let test_trace () =
  let itf levels =
    Printf.sprintf {|{ "vars": ["current", "lastEmitted"], "states": [ %s ] }|}
      (String.concat ", "
         (List.mapi
            (fun i level ->
              Printf.sprintf
                {|{ "#meta": { "index": %d }, "current": { "status": { "tag": "On" }, "level": { "#bigint": "%d" }, "tag": "t" }, "lastEmitted": { "#set": [] } }|}
                i level)
            levels))
  in
  let replay levels =
    Traces.Trace.verify_trace (Ears.Elaborate.spec (parse_string gauge)) (itf levels)
  in
  (match replay [ 0; 7 ] with
  | Ok _ -> ()
  | Error vs ->
      Alcotest.failf "a valid run: %s"
        (String.concat "; " (List.map Traces.Trace.string_of_violation vs)));
  match replay [ 0; 11 ] with
  | Ok _ -> Alcotest.fail "level = 11 is no Level"
  | Error vs ->
      let text = String.concat "; " (List.map Traces.Trace.string_of_violation vs) in
      Alcotest.(check bool) ("names the range: " ^ text) true (contains "Level (0..10)" text)

(* --- Diff --- *)

let diff old_src new_src =
  Diff.compare ~depth:2 ~proof_timeout_ms:0 ~proof_budget_ms:0 (parse_string old_src)
    (parse_string new_src)

let test_diff () =
  let replace sub by s = Str.global_replace (Str.regexp_string sub) by s in
  let with_percent decl =
    meter
      ~types:(decl ^ "\n  type Count = Int in 0..\n  type OrderId = String\n  type UserId = String")
      ()
  in
  (* Narrowing Percent narrows the param, the config and the stored field *)
  let t =
    diff
      (with_percent "  type Percent = Int in 0..100")
      (with_percent "  type Percent = Int in 0..50")
  in
  let shifts =
    List.map
      (fun (r : Diff.range_change) ->
        Printf.sprintf "%s %s" (Diff.slot_name r.slot)
          (match r.shift with Narrowed -> "narrowed" | Widened -> "widened" | Moved -> "moved"))
      t.ranges
  in
  Alcotest.(check (list string))
    "narrowed"
    [ "field pct narrowed"; "event Bump(by) narrowed"; "config cap narrowed" ]
    shifts;
  Alcotest.(check bool) "a narrower stored range weakens nothing" false (Diff.weakens t);
  Alcotest.(check bool)
    "the type change is reported" true
    (List.exists
       (fun (c : Diff.interface_change) ->
         match (c.item, c.delta) with
         | Type, Changed { before; after } ->
             before = "type Percent = Int in 0..100" && after = "type Percent = Int in 0..50"
         | ( ( Domain | Entity | State | Event | Command | Field | Enum | Terminal | Import | Const
             | Config | Definition | Type | Function ),
             (Added _ | Removed _ | Changed _) ) ->
             false)
       t.interface);
  (* Widening the stored field breaks the proofs that assumed its bound *)
  let wide =
    diff (meter ()) (meter () |> replace "entity Meter { pct: Percent" "entity Meter { pct: Int")
  in
  Alcotest.(check (list string)) "weakened" [ "range of field pct" ] (Diff.weakened wide);
  let report = Reports.Diff_report.to_markdown ~old_file:"a" ~new_file:"b" wide in
  Alcotest.(check bool) "the report says so" true (contains "WEAKENS the proofs" report)

(* --- Migration --- *)

let level_v1 =
  {|domain Tank {
  entity Tank { level: Int }
  states { Open, Done }
  initial Open where level == 0
  terminal Done
  events { Fill(by: Int), Finish }
  commands { }
}
[T-01] When Fill(by) occurs, if status == Open, the system shall stay and set level = level + by.
[T-02] When Finish occurs, if status == Open, the system shall transition to Done.
|}

let level_v2 =
  {|domain Tank {
  version 2
  type Level = Int in 0..100
  entity Tank { level: Level }
  states { Open, Done }
  initial Open where level == 0
  terminal Done
  events { Fill(by: Level), Finish }
  commands { }
}
[T-01] When Fill(by) occurs, if status == Open and level + by <= 100,
       the system shall stay and set level = level + by.
[T-02] When Finish occurs, if status == Open, the system shall transition to Done.
|}

let migrate items =
  let migration =
    match Ears.Parse.migration_of_string ({|migration Tank from "a" to "b"
|} ^ items) with
    | Ok m -> m
    | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:"migration" e)
  in
  let plan, static =
    Ears.Migration_plan.resolve ~old_spec:(parse_string level_v1) ~new_spec:(parse_string level_v2)
      migration
  in
  if static <> [] then Alcotest.failf "static findings:\n%s" (show static);
  (Migrate.check plan).findings

let test_migration () =
  (* v1 stores any Int: carrying it into a Level needs a proof or a clause
     (a sender on v1's contract may also send a Fill outside the range:
     migration-event-mismatch, not checked here) *)
  let fs = of_kind MigrationRangeViolation (migrate "") in
  Alcotest.(check (list (list string)))
    "every state"
    [ [ "MIG-=Open" ]; [ "MIG-=Done" ] ]
    (List.map (fun f -> f.rule_ids) fs);
  List.iter
    (fun f ->
      Alcotest.(check bool) "an error" true (f.severity = Error);
      Alcotest.(check bool)
        ("the range: " ^ f.message) true
        (contains "level outside Level (0..100)" f.message);
      Alcotest.(check bool) "a path" true (Option.is_some f.counterexample))
    fs;
  (* Clauses that map the values that do not fit settle it *)
  let fs =
    migrate
      {|[MIG-01] Open where level > 100 -> Open and set level = 100.
[MIG-02] Open where level < 0 -> Open and set level = 0.
[MIG-03] Open -> Open.
[MIG-04] Done where level > 100 or level < 0 -> Done and set level = 0.
[MIG-05] Done -> Done.
|}
  in
  none MigrationRangeViolation fs

(* --- Editor --- *)

(* A type is a declaration: hover shows it, definition jumps to it *)
let test_symbols () =
  let t = Langserver.Symbols.of_text (meter ()) in
  match Langserver.Symbols.find t "Percent" with
  | [ s ] ->
      Alcotest.(check string) "the declaration" "type Percent = Int in 0..100" s.decl;
      Alcotest.(check string) "the kind" "type" (Langserver.Symbols.kind_label s.kind);
      Alcotest.(check int) "its line" 1 s.line
  | found -> Alcotest.failf "expected one Percent, got %d" (List.length found)

(* --- TYPE-03: Units on nominal types --- *)

let test_units () =
  let valid =
    {|
domain Money {
  type Cents = Int in 0..
  type Dollars = Int in 0..
  const UNIT_CENTS: Cents = 100
  entity Wallet { balance: Cents, count: Int, usd: Dollars }
  states { Open, Closed }
  initial Open where balance == 0 and count == 0 and usd == 0
  terminal Closed
  events { Scale, Divide, Close }
  commands {}
}
[U-01] When Scale occurs, if status == Open, the system shall stay in Open and set balance = balance * 2.
[U-02] When Divide occurs, if status == Open, the system shall stay in Open and set count = balance / UNIT_CENTS, balance = balance / 2.
[U-03] When Close occurs, if status == Open, the system shall transition to Closed.
|}
  in
  let spec =
    match Ears.Parse.spec_of_string valid with
    | Ok s -> s
    | Error e -> Alcotest.failf "parse failed: %s" e.message
  in
  let errs = Ears.Finding.errors (Ears.Typecheck.check spec) in
  Alcotest.(check int) "valid unit algebra has 0 errors" 0 (List.length errs);

  let bad_mul =
    {|
domain Money {
  type Cents = Int in 0..
  const UNIT_CENTS: Cents = 100
  entity Wallet { balance: Cents }
  states { Open }
  initial Open where balance == 0
  events { Bad }
  commands {}
}
[U-01] When Bad occurs, if status == Open, the system shall stay in Open and set balance = balance * UNIT_CENTS.
|}
  in
  let s_mul = Result.get_ok (Ears.Parse.spec_of_string bad_mul) in
  let errs_mul = Ears.Finding.errors (Ears.Typecheck.check s_mul) in
  Alcotest.(check bool)
    "Cents * Cents rejected" true
    (List.exists (fun (f : Ears.Finding.finding) -> f.kind = TypeMismatch) errs_mul);

  let bad_div =
    {|
domain Money {
  type Cents = Int in 0..
  type Dollars = Int in 0..
  const UNIT_USD: Dollars = 1
  entity Wallet { balance: Cents, count: Int }
  states { Open }
  initial Open where balance == 0 and count == 0
  events { Bad }
  commands {}
}
[U-01] When Bad occurs, if status == Open, the system shall stay in Open and set count = balance / UNIT_USD.
|}
  in
  let s_div = Result.get_ok (Ears.Parse.spec_of_string bad_div) in
  let errs_div = Ears.Finding.errors (Ears.Typecheck.check s_div) in
  Alcotest.(check bool)
    "Cents / Dollars rejected" true
    (List.exists (fun (f : Ears.Finding.finding) -> f.kind = TypeMismatch) errs_div)

(* --- TYPE-02: Information-flow labels --- *)

let test_info_flow () =
  (* 1. Direct & transitive leak into external command without allows *)
  let leaky =
    {|
domain Users {
  entity User {
    email: String @pii,
    cached: String,
    public_id: String
  }
  states { Active, Done }
  initial Active
  terminal Done
  events {
    Copy,
    Notify(phone: String @pii),
    Finish
  }
  commands {
    SendEmail(addr: String) external allows pii,
    EmitMetric(label: String) external,
    SaveDb(addr: String) internal
  }
}
[IF-01] When Copy occurs, if status == Active, the system shall stay in Active and set cached = email and emit SaveDb(email), SendEmail(email).
[IF-02] When Notify(phone) occurs, if status == Active, the system shall stay in Active and emit EmitMetric(cached), EmitMetric(phone), EmitMetric(public_id).
[IF-03] When Finish occurs, if status == Active, the system shall transition to Done.
|}
  in
  let spec =
    match Ears.Parse.spec_of_string leaky with
    | Ok s -> s
    | Error e -> Alcotest.failf "parse failed: %s" e.message
  in
  let errs = Ears.Finding.errors (Ears.Typecheck.check spec) in
  let leaks = List.filter (fun (f : Ears.Finding.finding) -> f.kind = LabelLeak) errs in
  (* IF-01 is clean (internal SaveDb + external allows pii SendEmail).
     IF-02 has 2 leaks: cached (transitively @pii) and phone (event param @pii).
     public_id is clean. *)
  Alcotest.(check int) "exactly 2 label leaks in IF-02" 2 (List.length leaks);
  List.iter
    (fun (f : Ears.Finding.finding) ->
      Alcotest.(check (list string)) "leak attributed to IF-02" [ "IF-02" ] f.rule_ids)
    leaks

let () =
  Alcotest.run "types"
    [
      ( "type checking",
        [
          Alcotest.test_case "declarations" `Quick test_declarations;
          Alcotest.test_case "named types do not mix" `Quick test_mixing;
          Alcotest.test_case "units on nominal types (TYPE-03)" `Quick test_units;
          Alcotest.test_case "information-flow labels (TYPE-02)" `Quick test_info_flow;
        ] );
      ( "lint",
        [
          Alcotest.test_case "range-violation" `Quick test_range_violation;
          Alcotest.test_case "stored-field bounds" `Quick test_stored_bounds;
        ] );
      ("trace", [ Alcotest.test_case "replay" `Quick test_trace ]);
      ("diff", [ Alcotest.test_case "ranges and types" `Quick test_diff ]);
      ("migration", [ Alcotest.test_case "narrowed field" `Quick test_migration ]);
      ("editor", [ Alcotest.test_case "symbols" `Quick test_symbols ]);
    ]
