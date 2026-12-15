(* PERSIST-01: frozen versions, migration files and their resolution *)

open Test_util
module F = Ears.Finding
module M = Ears.Migration_ast
module P = Ears.Migration_plan
open Migrate_util

let checked ?old_spec ?new_spec ?depth ?proof_timeout_ms ?require_proof items =
  let plan, static = resolve ?old_spec ?new_spec items in
  let { Migrate.findings; evidence; _ } =
    Migrate.check ?depth ?proof_timeout_ms ?require_proof plan
  in
  (static @ findings, evidence)

let totality_of evidence state =
  match
    List.find_opt (fun (e : Migrate.evidence) -> e.subject = Migrate.Totality state) evidence
  with
  | Some e -> Migrate.describe_level e.level
  | None -> Alcotest.failf "no totality evidence for %s" state

let test_split_passes () =
  let findings, evidence = checked split_items in
  expect_kinds "the split" [] findings;
  Alcotest.(check string)
    "MIG-01 / SHP-19" "proved (inductive)"
    (level_of evidence ~clause:"MIG-01" ~rule:"SHP-19");
  Alcotest.(check string)
    "MIG-02 / SHP-20" "proved (inductive)"
    (level_of evidence ~clause:"MIG-02" ~rule:"SHP-20");
  Alcotest.(check bool)
    "every check of the migration inductive" true
    (List.for_all
       (fun (e : Migrate.evidence) ->
         match e.subject with
         | Totality _ | Preservation _ -> e.level = F.Proved Inductive
         | Continuation _ -> true)
       evidence);
  (* M5: the new version stays safe from the migrated entities *)
  Alcotest.(check bool)
    "every rule proved for migrated entities" true
    (List.for_all
       (fun (e : Migrate.evidence) ->
         match (e.subject, e.level) with
         | Continuation _, Proved _ | (Totality _ | Preservation _), _ -> true
         | Continuation _, (Bounded _ | Violated) -> false)
       evidence)

let test_naive_preservation () =
  let findings, evidence = checked "[MIG-01] DeliveryFailed -> AwaitingRedelivery.\n" in
  expect_kinds "naive" [ "migration-missing-field"; "migration-invariant-violation" ] findings;
  let f = List.nth findings 1 in
  Alcotest.(check (list string)) "clause and rule" [ "MIG-01"; "SHP-19" ] f.rule_ids;
  Alcotest.(check bool) "says violated" true (contains "violated" f.message);
  Alcotest.(check bool)
    "three attempts" true
    (List.mem ("delivery_attempts", F.Int 3) (Option.value f.witness ~default:[]));
  (* The path old code takes: three failures and two retries *)
  (match f.counterexample with
  | Some path ->
      Alcotest.(check int) "7 steps" 7 (List.length path.steps);
      Alcotest.(check (list string))
        "events"
        [
          "GenerateLabel";
          "HandOffToCarrier";
          "DeliveryAttemptFailed";
          "RetryDelivery";
          "DeliveryAttemptFailed";
          "RetryDelivery";
          "DeliveryAttemptFailed";
        ]
        (List.map (fun (st : F.step) -> st.event) path.steps)
  | None -> Alcotest.fail "no path");
  Alcotest.(check string) "evidence" "violated" (level_of evidence ~clause:"MIG-01" ~rule:"SHP-19")

let test_totality () =
  (* No clause for a state the new spec lacks *)
  let findings, _ = checked "[MIG-03] set return_reason = \"\".\n" in
  expect_kinds "no clause" [ "migration-unmapped-state" ] findings;
  Alcotest.(check (option string))
    "the state" (Some "DeliveryFailed") (List.hd findings).about_state;
  (* Guards that leave values uncovered *)
  let findings, _ =
    checked
      {|[MIG-01] DeliveryFailed where delivery_attempts < 2 -> AwaitingRedelivery.
[MIG-02] DeliveryFailed where delivery_attempts == 3 -> AwaitingReturn and set return_reason = "max".
[MIG-03] set return_reason = "".
|}
  in
  expect_kinds "a gap" [ "migration-unmapped-state" ] findings;
  Alcotest.(check bool)
    "the uncovered value" true
    (List.mem ("delivery_attempts", F.Int 2) (Option.value (List.hd findings).witness ~default:[]))

let test_overlap_and_dead () =
  let findings, _ =
    checked
      {|[MIG-01] DeliveryFailed where delivery_attempts < 3 -> AwaitingRedelivery.
[MIG-02] DeliveryFailed where delivery_attempts >= 2 -> AwaitingReturn and set return_reason = "max".
[MIG-04] DeliveryFailed where delivery_attempts > 3 -> AwaitingReturn and set return_reason = "never".
[MIG-05] DeliveryFailed -> AwaitingReturn and set return_reason = "late".
[MIG-03] set return_reason = "".
|}
  in
  expect_kinds "overlap and dead"
    [
      "migration-overlap";
      "migration-overlap";
      "migration-overlap";
      "migration-dead-clause";
      "migration-dead-clause";
    ]
    findings;
  let ids kind =
    List.filter_map
      (fun (f : F.finding) ->
        if F.string_of_kind f.kind = kind then Some (String.concat "/" f.rule_ids) else None)
      findings
  in
  Alcotest.(check (list string))
    "overlaps"
    [ "MIG-01/MIG-02"; "MIG-01/MIG-05"; "MIG-02/MIG-05" ]
    (ids "migration-overlap");
  (* MIG-04's guard is unsatisfiable under SHP-01; MIG-05 is shadowed *)
  Alcotest.(check (list string)) "dead" [ "MIG-04"; "MIG-05" ] (ids "migration-dead-clause");
  let dead =
    List.filter (fun (f : F.finding) -> F.string_of_kind f.kind = "migration-dead-clause") findings
  in
  Alcotest.(check bool)
    "unsatisfiable" true
    (contains "satisfies its guard" (List.nth dead 0).message);
  Alcotest.(check bool) "shadowed" true (contains "earlier clause" (List.nth dead 1).message)

let test_host_values () =
  let findings, evidence =
    checked
      {|[MIG-01] DeliveryFailed where delivery_attempts < 3 -> AwaitingRedelivery.
[MIG-02] DeliveryFailed where delivery_attempts == 3 -> AwaitingReturn
         and set return_reason = host ensures return_reason != "".
[MIG-03] set return_reason = "".
|}
  in
  expect_kinds "assumed" [ "migration-host-assumption" ] findings;
  Alcotest.(check string)
    "preserved under the assumption" "proved (inductive)"
    (level_of evidence ~clause:"MIG-02" ~rule:"SHP-20");
  let findings, _ =
    checked
      {|[MIG-01] DeliveryFailed where delivery_attempts < 3 -> AwaitingRedelivery.
[MIG-02] DeliveryFailed where delivery_attempts == 3 -> AwaitingReturn
         and set return_reason = host ensures return_reason != "x".
[MIG-03] set return_reason = "".
|}
  in
  expect_kinds "too weak" [ "migration-invariant-violation"; "migration-host-assumption" ] findings

(* No reachable entity of DeliveryFailed has 0 attempts, though the old
   invariants admit one: SHP-10 and SHP-16 count every failure *)
let unreachable_items =
  {|[MIG-01] DeliveryFailed where delivery_attempts == 0 -> AwaitingReturn.
[MIG-02] DeliveryFailed where delivery_attempts > 0 and delivery_attempts < 3 -> AwaitingRedelivery.
[MIG-03] DeliveryFailed where delivery_attempts == 3 -> AwaitingReturn
         and set return_reason = "max-attempts".
[MIG-04] set return_reason = "".
|}

let test_proved_unreachable () =
  (* MIG-01 breaks SHP-20 (an empty return reason) only for entities old
     code cannot produce: Spacer proves it, so no finding stands, but the
     clause never applies *)
  let findings, evidence = checked unreachable_items in
  expect_kinds "proved" [ "migration-dead-clause" ] findings;
  Alcotest.(check bool) "says Spacer" true (contains "Spacer proves" (List.hd findings).message);
  Alcotest.(check string)
    "MIG-01 / SHP-20" "proved (spacer)"
    (level_of evidence ~clause:"MIG-01" ~rule:"SHP-20");
  (* Without MIG-01, the 0 attempts are unmapped, but only unreachably *)
  let without =
    {|[MIG-02] DeliveryFailed where delivery_attempts > 0 and delivery_attempts < 3 -> AwaitingRedelivery.
[MIG-03] DeliveryFailed where delivery_attempts == 3 -> AwaitingReturn
         and set return_reason = "max-attempts".
[MIG-04] set return_reason = "".
|}
  in
  let findings, evidence = checked without in
  expect_kinds "exempt" [] findings;
  Alcotest.(check string) "totality" "proved (spacer)" (totality_of evidence "DeliveryFailed");
  (* A bounded search is not enough to exempt them *)
  let findings, evidence = checked ~proof_timeout_ms:0 without in
  expect_kinds "bounded" [ "migration-unmapped-state" ] findings;
  let f = List.hd findings in
  Alcotest.(check bool) "still an error" true (f.severity = F.Error);
  Alcotest.(check bool) "says why" true (contains "no path of up to 8 steps" f.message);
  Alcotest.(check bool)
    "the unreachable values" true
    (List.mem ("delivery_attempts", F.Int 0) (Option.value f.witness ~default:[]));
  Alcotest.(check string) "bounded" "bounded (depth 8)" (totality_of evidence "DeliveryFailed");
  (* Clauses that overlap only on unreachable entities *)
  let overlapping =
    {|[MIG-01] DeliveryFailed where delivery_attempts == 0 -> AwaitingReturn and set return_reason = "none".
[MIG-02] DeliveryFailed where delivery_attempts < 3 -> AwaitingRedelivery.
[MIG-03] DeliveryFailed where delivery_attempts == 3 -> AwaitingReturn
         and set return_reason = "max-attempts".
[MIG-04] set return_reason = "".
|}
  in
  let findings, _ = checked overlapping in
  expect_kinds "proved apart" [ "migration-dead-clause" ] findings;
  let findings, _ = checked ~proof_timeout_ms:0 overlapping in
  expect_kinds "bounded" [ "migration-overlap" ] findings;
  Alcotest.(check bool) "a note" true ((List.hd findings).severity = F.Note)

let test_bounded_preservation () =
  (* Without Spacer, MIG-01's violation of SHP-20 is only bounded: a
     warning, an error with --require-proof *)
  let findings, evidence = checked ~proof_timeout_ms:0 unreachable_items in
  expect_kinds "bounded" [ "migration-invariant-violation" ] findings;
  let f = List.hd findings in
  Alcotest.(check bool) "a warning" true (f.severity = F.Warning);
  Alcotest.(check (list string)) "clause and rule" [ "MIG-01"; "SHP-20" ] f.rule_ids;
  Alcotest.(check bool) "no path" true (f.counterexample = None);
  Alcotest.(check string)
    "evidence" "bounded (depth 8)"
    (level_of evidence ~clause:"MIG-01" ~rule:"SHP-20");
  let findings, _ = checked ~proof_timeout_ms:0 ~require_proof:true unreachable_items in
  let f =
    match List.filter (fun (f : F.finding) -> f.kind = F.MigrationInvariantViolation) findings with
    | [ f ] -> f
    | _ -> Alcotest.failf "required:\n%s" (show findings)
  in
  Alcotest.(check bool) "an error" true (f.severity = F.Error);
  Alcotest.(check bool) "says so" true (contains "--require-proof" f.message);
  (* Without paths either, it is bounded by one step *)
  let _, evidence = checked ~depth:0 ~proof_timeout_ms:0 unreachable_items in
  Alcotest.(check string)
    "one step" "bounded (one step)"
    (level_of evidence ~clause:"MIG-01" ~rule:"SHP-20")

(* A state no rule leads to stays out of the new spec without a clause *)
let test_unreachable_state () =
  let spec source =
    match Ears.Parse.spec_of_string source with
    | Ok s -> s
    | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:"spec" e)
  in
  let old_spec =
    spec
      {|domain Door {
  entity Door { opened: Int }
  states { Closed, Open, Jammed }
  initial Closed where opened == 0
  events { Push }
  commands { }
}
[D-01] When Push() occurs, if status == Closed, the system shall transition to Open and set opened = opened + 1.
|}
  and new_spec =
    spec
      {|domain Door {
  version 2
  entity Door { opened: Int }
  states { Closed, Open }
  initial Closed where opened == 0
  events { Push }
  commands { }
}
[D-01] When Push() occurs, if status == Closed, the system shall transition to Open and set opened = opened + 1.
|}
  in
  let plan, static =
    P.resolve ~old_spec ~new_spec (migration {|migration Door from "a" to "b"
|})
  in
  expect_kinds "static" [] static;
  let { Migrate.findings; evidence; _ } = Migrate.check plan in
  expect_kinds "exempt" [ "migration-unmapped-state" ] findings;
  let f = List.hd findings in
  Alcotest.(check bool) "a note" true (f.severity = F.Note);
  Alcotest.(check bool) "proved unreachable" true (contains "Spacer proves" f.message);
  Alcotest.(check string) "evidence" "proved (spacer)" (totality_of evidence "Jammed");
  let { Migrate.findings; _ } = Migrate.check ~proof_timeout_ms:0 plan in
  expect_kinds "bounded is not enough" [ "migration-unmapped-state" ] findings;
  Alcotest.(check bool) "an error" true ((List.hd findings).severity = F.Error)

let parse_spec source =
  match Ears.Parse.spec_of_string source with
  | Ok s -> s
  | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:"spec" e)

(* A tank fills up to its cap, which v2 adds (3 for new tanks), and holds
   its valve from filling until it is sealed. v1 declares no resources:
   what its history holds is counted with v2's declarations. *)
let tank_v1 =
  parse_spec
    {|domain Tank {
  entity Tank { level: Int }
  states { Empty, Filling, Full }
  initial Empty where level == 0
  terminal Full
  events { Fill, Top, Seal }
  commands { Lock, Unlock }
}
[T-01] Every Tank shall have level >= 0.
[T-03] When Fill() occurs, if status == Empty, the system shall transition to Filling
       and set level = 1 and emit Lock().
[T-04] When Top() occurs, if status == Filling and level < 3, the system shall transition to Filling
       and set level = level + 1.
[T-05] When Seal() occurs, if status == Filling and level >= 2, the system shall transition to Full
       and emit Unlock().
|}

let tank_v2 =
  parse_spec
    {|domain Tank {
  version 2
  entity Tank { level: Int, cap: Int }
  states { Empty, Filling, Full }
  initial Empty where level == 0 and cap == 3
  terminal Full
  events { Fill, Top, Seal }
  commands { Lock acquires valve, Unlock releases valve }
}
[T-01] Every Tank shall have level >= 0.
[T-02] Every Tank shall have level <= 3.
[T-03] When Fill() occurs, if status == Empty, the system shall transition to Filling
       and set level = 1 and emit Lock().
[T-04] When Top() occurs, if status == Filling and level < cap, the system shall transition to Filling
       and set level = level + 1.
[T-05] When Seal() occurs, if status == Filling and level >= 2, the system shall transition to Full
       and emit Unlock().
|}

let tank items =
  let plan, static =
    P.resolve ~old_spec:tank_v1 ~new_spec:tank_v2
      (migration ({|migration Tank from "a" to "b"
|} ^ items))
  in
  expect_kinds "static" [] static;
  Migrate.check plan

let continuation_of evidence name =
  match
    List.find_opt
      (fun (e : Migrate.evidence) ->
        match e.subject with
        | Continuation subject -> F.subject_name subject = name
        | Totality _ | Preservation _ -> false)
      evidence
  with
  | Some e -> Migrate.describe_level e.level
  | None -> Alcotest.failf "no continuation evidence for %s" name

let test_continuation () =
  (* v2's tanks stay within 3 from its initial states; migrated ones with
     the same cap do too *)
  let { Migrate.findings; evidence; _ } = tank "[M-1] set cap = 3.\n" in
  expect_kinds "safe" [] findings;
  Alcotest.(check string) "T-02" "proved (spacer)" (continuation_of evidence "T-02");
  Alcotest.(check string)
    "the valve" "proved (spacer)"
    (continuation_of evidence "obligation valve");
  (* A larger cap lets a migrated tank overflow, though every migrated
     state satisfies T-02 *)
  let { Migrate.findings; evidence; _ } = tank "[M-1] set cap = 5.\n" in
  expect_kinds "overflow" [ "migration-reaches-violation" ] findings;
  let f = List.hd findings in
  Alcotest.(check bool) "an error" true (f.severity = F.Error);
  Alcotest.(check bool)
    "the clause, the rule that breaks it, the rule" true
    (List.mem "T-04" f.rule_ids && List.mem "T-02" f.rule_ids);
  Alcotest.(check bool)
    "the old entity" true
    (List.mem_assoc "level" (Option.value f.witness ~default:[]));
  (match f.counterexample with
  | Some path ->
      (* Through the migration: the old path, the migration, the new path *)
      Alcotest.(check (list string))
        "events"
        [ "Fill"; "Top"; "Top"; "migrate"; "Top" ]
        (List.map (fun (st : F.step) -> st.event) path.steps);
      let migrated = List.nth path.steps 3 in
      Alcotest.(check bool)
        "by the implicit clause" true
        (migrated.outcome = F.Transitioned "MIG-=Filling");
      Alcotest.(check bool) "into a tank with cap 5" true (List.mem ("cap", F.Int 5) migrated.state)
  | None -> Alcotest.fail "no path");
  Alcotest.(check string) "violated" "violated" (continuation_of evidence "T-02");
  (* A cap of 1 strands a tank in Filling: it can neither top up nor be
     sealed *)
  let { Migrate.findings; _ } = tank "[M-1] set cap = 1.\n" in
  expect_kinds "stuck" [ "migration-deadlock" ] findings;
  let f = List.hd findings in
  Alcotest.(check bool) "a warning" true (f.severity = F.Warning);
  Alcotest.(check (option string))
    "in Filling" (Some "Filling")
    (Option.bind f.counterexample (fun (p : F.counterexample) ->
         match List.rev p.steps with
         | st :: _ -> (
             match List.assoc_opt "status" st.state with Some (F.State s) -> Some s | _ -> None)
         | [] -> (
             match List.assoc_opt "status" p.initial with Some (F.State s) -> Some s | _ -> None)))

(* The units a migrated entity holds are what its old history acquired,
   by v2's declarations: sealing a filling tank by migration leaks the
   valve that filling locked *)
let test_continuation_obligations () =
  let { Migrate.findings; evidence; _ } = tank "[M-1] set cap = 3.\n[M-2] Filling -> Full.\n" in
  expect_kinds "leak" [ "migration-reaches-violation" ] findings;
  let f = List.hd findings in
  Alcotest.(check bool) "names the clause" true (List.mem "M-2" f.rule_ids);
  Alcotest.(check bool) "says leak" true (contains "holds a unit of valve" f.message);
  (* The old spec's path that locks the valve; M-2 then ends the lifecycle *)
  Alcotest.(check (option (list string)))
    "the old path" (Some [ "Fill" ])
    (Option.map
       (fun (p : F.counterexample) -> List.map (fun (st : F.step) -> st.event) p.steps)
       f.counterexample);
  Alcotest.(check bool)
    "the old entity" true
    (List.mem ("status", F.State "Filling") (Option.value f.witness ~default:[]));
  Alcotest.(check string) "violated" "violated" (continuation_of evidence "obligation valve");
  (* Without proofs, a rule is bounded; --require-proof makes that an error *)
  let plan, _ =
    P.resolve ~old_spec:tank_v1 ~new_spec:tank_v2
      (migration {|migration Tank from "a" to "b"
[M-1] set cap = 3.
|})
  in
  let { Migrate.findings; evidence; _ } = Migrate.check ~proof_timeout_ms:0 plan in
  Alcotest.(check bool) ("bounded passes: " ^ show findings) false (F.has_errors findings);
  Alcotest.(check string) "bounded" "bounded (depth 8)" (continuation_of evidence "T-02");
  let { Migrate.findings; _ } = Migrate.check ~proof_timeout_ms:0 ~require_proof:true plan in
  Alcotest.(check bool)
    "required" true
    (List.exists
       (fun (f : F.finding) -> f.kind = F.MigrationReachesViolation && f.severity = F.Error)
       findings)

(* A [@critical] rule of the new version needs a proof for migrated
   entities too, without --require-proof *)
let test_continuation_critical () =
  let critical_v2 =
    {
      tank_v2 with
      rules =
        List.map
          (fun (r : Ears.Ast.rule) -> if r.id = "T-02" then { r with critical = true } else r)
          tank_v2.rules;
    }
  in
  let plan, _ =
    P.resolve ~old_spec:tank_v1 ~new_spec:critical_v2
      (migration {|migration Tank from "a" to "b"
[M-1] set cap = 3.
|})
  in
  let { Migrate.findings; _ } = Migrate.check ~proof_timeout_ms:0 plan in
  let f =
    match
      List.filter
        (fun (f : F.finding) -> f.kind = F.MigrationReachesViolation && f.rule_ids = [ "T-02" ])
        findings
    with
    | [ f ] -> f
    | _ -> Alcotest.failf "expected one error for T-02:\n%s" (show findings)
  in
  Alcotest.(check bool) "an error" true (f.severity = F.Error);
  Alcotest.(check bool) f.message true (contains "@critical" f.message);
  (* With Spacer it is proved, so the migration passes *)
  let { Migrate.findings; evidence; _ } = Migrate.check plan in
  Alcotest.(check bool) ("proved passes: " ^ show findings) false (F.has_errors findings);
  Alcotest.(check string) "proved" "proved (spacer)" (continuation_of evidence "T-02")

(* Collections carry their elements and keys, also into a renamed field *)
let test_collections () =
  let spec source =
    match Ears.Parse.spec_of_string source with
    | Ok s -> s
    | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:"spec" e)
  in
  let old_spec =
    spec
      {|domain Bag {
  entity Bag { tags: Set<String>, owners: Map<String, Int> }
  states { Open, Sealed }
  initial Open
  events { Seal }
  commands { }
}
[B-01] While in Sealed, Bag shall have "x" in tags and "a" in owners and owners["a"] > 0.
[B-02] When Seal() occurs, if status == Open, the system shall transition to Sealed
       and set tags = add(tags, "x"), owners = put(owners, "a", 1).
|}
  and new_spec =
    spec
      {|domain Bag {
  version 2
  entity Bag { labels: Set<String>, owners: Map<String, Int> }
  states { Open, Closed }
  initial Open
  events { Seal }
  commands { }
}
[B-01] While in Closed, Bag shall have "x" in labels and "a" in owners and owners["a"] > 0.
[B-02] When Seal() occurs, if status == Open, the system shall transition to Closed
       and set labels = add(labels, "x"), owners = put(owners, "a", 1).
|}
  in
  let plan, static =
    P.resolve ~old_spec ~new_spec
      (migration
         {|migration Bag from "a" to "b"
[M-1] Sealed -> Closed.
[M-2] drop field tags.
[M-3] set labels = tags.
|})
  in
  expect_kinds "static" [] static;
  let { Migrate.findings; evidence; _ } = Migrate.check plan in
  expect_kinds "carried" [] findings;
  Alcotest.(check string)
    "inductive" "proved (inductive)"
    (level_of evidence ~clause:"M-1" ~rule:"B-01");
  (* An empty Set does not hold "x" *)
  let plan, _ =
    P.resolve ~old_spec ~new_spec
      (migration {|migration Bag from "a" to "b"
[M-1] Sealed -> Closed.
[M-2] drop field tags.
|})
  in
  let { Migrate.findings; _ } = Migrate.check plan in
  expect_kinds "empty" [ "migration-invariant-violation" ] findings

(* A job asks once and waits for the answer. v2 adds Held, where the
   answer may be rejected, and Resume out of it. *)
let job_v1 =
  parse_spec
    {|domain Job {
  entity Job { n: Int }
  states { Idle, Waiting, Done }
  initial Idle where n == 0
  terminal Done
  events { Start, Answer, Poke }
  commands { Ask(n: Int) replies Answer }
}
[J-00] Every Job shall have n >= 0.
[J-01] When Start() occurs, if status == Idle, the system shall transition to Waiting and emit Ask(n).
[J-02] When Answer() occurs, if status == Waiting, the system shall transition to Done.
[J-03] When Poke() occurs, if status == Idle, the system shall stay and set n = n + 1.
|}

let job_v2 ?(poke = "Poke") ?(poke_rule = "the system shall stay and set n = n + 1")
    ?(held = "the system shall reject with \"held\"") () =
  parse_spec
    (Printf.sprintf
       {|domain Job {
  version 2
  entity Job { n: Int }
  states { Idle, Waiting, Held, Done }
  initial Idle where n == 0
  terminal Done
  events { Start, Answer, %s, Resume }
  commands { Ask(n: Int) replies Answer }
}
[J-00] Every Job shall have n >= 0.
[J-01] When Start() occurs, if status == Idle, the system shall transition to Waiting and emit Ask(n).
[J-02] When Answer() occurs, if status == Waiting, the system shall transition to Done.
[J-03] When %s occurs, if status == Idle, %s.
[J-04] When Answer() occurs, if status == Held, %s.
[J-05] When Resume() occurs, if status == Held, the system shall transition to Waiting.
|}
       poke
       (if poke = "Poke" then "Poke()" else poke)
       poke_rule held)

let job ?depth ?(new_spec = job_v2 ()) items =
  let plan, static =
    P.resolve ~old_spec:job_v1 ~new_spec (migration ({|migration Job from "a" to "b"
|} ^ items))
  in
  expect_kinds "static" [] static;
  (Migrate.check ?depth plan).findings

let events_of (f : F.finding) =
  Option.map
    (fun (p : F.counterexample) -> List.map (fun (st : F.step) -> st.event) p.steps)
    f.counterexample

let test_in_flight_replies () =
  (* Waiting jobs stay waiting: the answer is handled *)
  expect_kinds ~event_changes:true "identity" [] (job "");
  (* Held rejects the answer a waiting job still owes *)
  let findings = job "[M-1] Waiting -> Held.\n" in
  expect_kinds "held" [ "migration-unhandled-reply" ] findings;
  let f = List.hd findings in
  Alcotest.(check bool) "error" true (f.severity = F.Error);
  Alcotest.(check (list string)) "rules" [ "M-1"; "J-01" ] f.rule_ids;
  (* The old path to a waiting job (it may poke first), the migration,
     then the answer *)
  let ends_with suffix l =
    let n = List.length l and k = List.length suffix in
    n >= k && List.filteri (fun i _ -> i >= n - k) l = suffix
  in
  Alcotest.(check bool)
    "through the migration" true
    (ends_with [ "Start"; "migrate"; "Answer" ] (Option.value (events_of f) ~default:[]));
  Alcotest.(check bool) "says rejects" true (contains "rejects it (J-04)" f.message);
  (* Held handles it *)
  expect_kinds "handled" []
    (job
       ~new_spec:(job_v2 ~held:"the system shall transition to Done" ())
       "[M-1] Waiting -> Held.\n");
  (* With no paths, a migrated entity that satisfies the invariants still
     receives it so: a warning *)
  let findings = job ~depth:0 "[M-1] Waiting -> Held.\n" in
  expect_kinds "unbounded" [ "migration-unhandled-reply" ] findings;
  Alcotest.(check bool) "warning" true ((List.hd findings).severity = F.Warning);
  (* The answer gains a param: the replies owed under the old contract do
     not fit *)
  let new_spec =
    parse_spec
      {|domain Job {
  version 2
  entity Job { n: Int }
  states { Idle, Waiting, Done }
  initial Idle where n == 0
  terminal Done
  events { Start, Answer(ok: Bool), Poke }
  commands { Ask(n: Int) replies Answer }
}
[J-00] Every Job shall have n >= 0.
[J-01] When Start() occurs, if status == Idle, the system shall transition to Waiting and emit Ask(n).
[J-02] When Answer(ok: Bool) occurs, if status == Waiting, the system shall transition to Done.
[J-03] When Poke() occurs, if status == Idle, the system shall stay and set n = n + 1.
|}
  in
  let findings = job ~new_spec "" in
  expect_kinds "mismatch" [ "migration-reply-mismatch" ] findings;
  let f = List.hd findings in
  Alcotest.(check bool) "names both" true (contains "the new one Answer(ok: Bool)" f.message);
  Alcotest.(check (option (list string))) "old code emits Ask" (Some [ "Start" ]) (events_of f)

let test_mixed_version_events () =
  (* Poke gains a param *)
  let findings = job ~new_spec:(job_v2 ~poke:"Poke(by: String)" ()) "" in
  expect_kinds ~event_changes:true "mismatch" [ "migration-event-mismatch" ] findings;
  let f = List.hd findings in
  Alcotest.(check bool) "error" true (f.severity = F.Error);
  Alcotest.(check (option (list string))) "the old spec accepts it" (Some [ "Poke" ]) (events_of f);
  (* Idle jobs now reject Poke: a note per changed handling *)
  let findings = job ~new_spec:(job_v2 ~poke_rule:"the system shall reject with \"no\"" ()) "" in
  expect_kinds ~event_changes:true "changed" [ "migration-event-changed" ] findings;
  let f = List.hd findings in
  Alcotest.(check bool) "note" true (f.severity = F.Note);
  Alcotest.(check (list string)) "rules" [ "MIG-=Idle"; "J-03"; "J-03" ] f.rule_ids;
  Alcotest.(check bool)
    "before and after" true
    (contains "the old version moves to Idle (J-03), the new one rejects it (J-03)" f.message);
  (* A transition counts as the same when the clauses migrate its target:
     Start leads to Waiting, which the migration maps to Held, where v2's
     Start leads *)
  let new_spec =
    parse_spec
      {|domain Job {
  version 2
  entity Job { n: Int }
  states { Idle, Held, Done }
  initial Idle where n == 0
  terminal Done
  events { Start, Answer, Poke }
  commands { Ask(n: Int) replies Answer }
}
[J-00] Every Job shall have n >= 0.
[J-01] When Start() occurs, if status == Idle, the system shall transition to Held and emit Ask(n).
[J-02] When Answer() occurs, if status == Held, the system shall transition to Done.
[J-03] When Poke() occurs, if status == Idle, the system shall stay and set n = n + 1.
|}
  in
  expect_kinds ~event_changes:true "renamed" [] (job ~new_spec "[M-1] Waiting -> Held.\n")

let test_migrate_cli () =
  (* Run 2: the naive mapping *)
  let code, _, err = run [ "migrate"; "check"; fixture "naive.migrate" ] in
  Alcotest.(check int) "naive fails" 1 code;
  List.iter
    (fun sub -> Alcotest.(check bool) sub true (contains sub err))
    [
      "error[migration-missing-field]";
      "error[migration-invariant-violation] MIG-01, SHP-19";
      "violated, the old spec reaches the entity";
      "counterexample (7 steps";
      "MIG-=Returned";
      "Returned -> Returned (implicit)";
      "MIG-01 keeps SHP-19                      violated";
      (* The draft's DeliveryAttemptFailed(reason) breaks the replies in flight *)
      "error[migration-reply-mismatch] SHP-08, SHP-11: DeliveryAttemptFailed, a reply to \
       DispatchCarrier";
      "the new one DeliveryAttemptFailed(reason: String)";
    ];
  (* Run 3: the split *)
  let code, _, err = run [ "migrate"; "check"; fixture "split.migrate" ] in
  Alcotest.(check int) ("split passes: " ^ err) 0 code;
  Alcotest.(check bool) "evidence" true (contains "MIG-01 keeps SHP-19" err);
  (* JSON *)
  let code, out, err = run [ "migrate"; "check"; fixture "naive.migrate"; "--format"; "json" ] in
  Alcotest.(check int) "json exit" 1 code;
  Alcotest.(check string) "nothing on stderr" "" err;
  let json = Yojson.Safe.from_string out in
  let open Yojson.Safe.Util in
  Alcotest.(check string) "command" "migrate check" (json |> member "command" |> to_string);
  Alcotest.(check (list string))
    "kinds"
    [ "migration-missing-field"; "migration-invariant-violation"; "migration-reply-mismatch" ]
    (json |> member "findings" |> to_list |> List.map (fun f -> f |> member "kind" |> to_string));
  let migration = json |> member "migration" in
  Alcotest.(check int) "to version" 2 (migration |> member "to" |> member "version" |> to_int);
  let evidence = migration |> member "evidence" |> to_list in
  Alcotest.(check bool)
    "violated" true
    (List.exists
       (fun e ->
         e |> member "rule" = `String "SHP-19" && e |> member "level" |> to_string = "violated")
       evidence);
  Alcotest.(check bool)
    "inductive, in lint's vocabulary" true
    (List.exists
       (fun e ->
         e |> member "check" = `String "totality"
         && e |> member "level" |> to_string = "proved"
         && e |> member "method" |> to_string = "inductive")
       evidence);
  (* An edited snapshot *)
  let dir = Filename.temp_dir "orthos_migrate" "" in
  let copy name content =
    Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc content)
  in
  let read name = In_channel.with_open_bin (fixture name) In_channel.input_all in
  Sys.mkdir (Filename.concat dir "versions") 0o755;
  copy "versions/shipment@1.orthos"
    (read "versions/shipment@1.orthos" ^ "\n[SHP-99] Every Shipment shall have carrier != \"x\".\n");
  copy "shipment.orthos" (read "shipment.orthos");
  copy "split.migrate" (read "split.migrate");
  let code, _, err = run [ "migrate"; "check"; Filename.concat dir "split.migrate" ] in
  Alcotest.(check int) "edited snapshot" 1 code;
  Alcotest.(check bool) "says edited" true (contains "edited after it was frozen" err);
  (* A file that does not exist, a syntax error *)
  copy "broken.migrate" "migration Shipment from \"nowhere.orthos\" to \"shipment.orthos\"\n";
  let code, _, _ = run [ "migrate"; "check"; Filename.concat dir "broken.migrate" ] in
  Alcotest.(check int) "missing spec" 2 code;
  copy "bad.migrate" "migration Shipment from\n";
  let code, _, _ = run [ "migrate"; "check"; Filename.concat dir "bad.migrate" ] in
  Alcotest.(check int) "syntax error" 2 code

let () =
  Alcotest.run "migrate_checks"
    [
      ( "check",
        [
          Alcotest.test_case "the split passes" `Quick test_split_passes;
          Alcotest.test_case "naive preservation" `Quick test_naive_preservation;
          Alcotest.test_case "totality" `Quick test_totality;
          Alcotest.test_case "overlap and dead clauses" `Quick test_overlap_and_dead;
          Alcotest.test_case "host values" `Quick test_host_values;
          Alcotest.test_case "proved unreachable" `Quick test_proved_unreachable;
          Alcotest.test_case "bounded preservation" `Quick test_bounded_preservation;
          Alcotest.test_case "unreachable state" `Quick test_unreachable_state;
          Alcotest.test_case "safe continuation" `Quick test_continuation;
          Alcotest.test_case "obligations of migrated entities" `Quick test_continuation_obligations;
          Alcotest.test_case "critical rules of migrated entities" `Quick test_continuation_critical;
          Alcotest.test_case "collections" `Quick test_collections;
          Alcotest.test_case "in-flight replies" `Quick test_in_flight_replies;
          Alcotest.test_case "mixed-version events" `Quick test_mixed_version_events;
          Alcotest.test_case "orthos migrate check" `Quick test_migrate_cli;
        ] );
    ]
