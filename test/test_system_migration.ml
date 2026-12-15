(* [orthos migrate check m.migrate --system s.system]: a migration of a
   member spec keeps the system's invariants for the stored members *)

open System_fixtures
open Ears.Finding

let invariants =
  invariants
  ^ {|
[S-92] Every i, j in items shall have i.closed == j.closed.
[S-93] The system shall have count(i in items where i.status == Item::New) <= 1.
|}

(* The shop with item v2, and the plan from item v1 *)
let setup ?(invariants = invariants) migration =
  let path = shop ~item:item_v2 ~invariants () in
  let old_spec =
    match Ears.Parse.spec_of_string (item ()) with
    | Ok s -> s
    | Error e -> Alcotest.failf "item v1: %s" (Ears.Parse.string_of_error ~file:"item" e)
  in
  let new_spec =
    match Ears.Parse.spec_of_string item_v2 with
    | Ok s -> s
    | Error e -> Alcotest.failf "item v2: %s" (Ears.Parse.string_of_error ~file:"item" e)
  in
  let m =
    match Ears.Parse.migration_of_string migration with
    | Ok m -> m
    | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:"migration" e)
  in
  let plan, static = Ears.Migration_plan.resolve ~old_spec ~new_spec m in
  if Ears.Finding.errors static <> [] then Alcotest.failf "the plan:\n%s" (show static);
  let loaded =
    match (System.Load.load path).loaded with
    | Some l -> l
    | None -> Alcotest.fail "the shop does not load"
  in
  (path, loaded, plan)

let level id (r : System.Migration.result) =
  match List.find_opt (fun (e : evidence) -> e.subject = Rule id) r.evidence with
  | Some e -> e.level
  | None -> Alcotest.failf "no evidence for %s" id

let is_proved = function Proved _ -> true | Bounded _ | Violated -> false

let test_kept () =
  let _, loaded, plan = setup carried in
  let r = System.Migration.check loaded plan in
  Alcotest.(check string) "no findings" "" (show r.findings);
  List.iter
    (fun id -> Alcotest.(check bool) (id ^ " proved") true (is_proved (level id r)))
    [ "S-90"; "S-91"; "S-92"; "S-93"; "items.group" ]

(* Items stored while the hub is closed migrate as open: S-90 breaks, on a
   path of the old system; two items still agree with each other *)
let test_broken () =
  let _, loaded, plan = setup reopened in
  let r = System.Migration.check loaded plan in
  (match r.findings with
  | [ f ] ->
      Alcotest.(check (list string)) "the invariant" [ "S-90" ] f.rule_ids;
      Alcotest.(check bool) "an error" true (f.severity = Error);
      Alcotest.(check bool) "the kind" true (f.kind = MigrationInvariantViolation);
      Alcotest.(check bool)
        ("what it migrates to: " ^ f.message)
        true
        (Test_util.contains "closed = false" f.message
        && Test_util.contains "status = Active" f.message);
      let path = Option.get f.counterexample in
      Alcotest.(check bool)
        "the hub closes on the path" true
        (List.exists (fun (s : step) -> s.event = "Close") path.steps)
  | fs -> Alcotest.failf "expected one violation, got:\n%s" (show fs));
  Alcotest.(check bool) "S-92 kept" true (is_proved (level "S-92" r))

(* A count past 3 is followed through members the proof does not track,
   which the migration would change too: a warning, and no evidence *)
let test_untracked_members () =
  let invariants =
    invariants
    ^ {|
[S-94] The system shall have count(i in items where i.status == Item::New) <= 5.
|}
  in
  let _, loaded, plan = setup ~invariants carried in
  let r = System.Migration.check loaded plan in
  (match r.findings with
  | [ f ] ->
      Alcotest.(check bool) "a warning" true (f.severity = Warning);
      Alcotest.(check bool) "names S-94" true (List.mem "S-94" f.rule_ids);
      Alcotest.(check bool)
        ("why: " ^ f.message) true
        (Test_util.contains "does not settle" f.message)
  | fs -> Alcotest.failf "expected one warning, got:\n%s" (show fs));
  Alcotest.(check int) "no evidence" 0 (List.length r.evidence);
  let r = System.Migration.check ~require_proof:true loaded plan in
  Alcotest.(check bool)
    "an error when proof is required" true
    (List.for_all (fun (f : finding) -> f.severity = Error) r.findings)

let test_wrong_version () =
  let _, loaded, plan = setup carried in
  let loaded =
    {
      loaded with
      members = List.map (fun (a, s) -> (a, { s with Ears.Ast.version = 3 })) loaded.members;
    }
  in
  match (System.Migration.check loaded plan).findings with
  | [ f ] ->
      Alcotest.(check bool) "says so" true (Test_util.contains "migration goes to v2" f.message)
  | fs -> Alcotest.failf "expected one finding, got:\n%s" (show fs)

(* Through the CLI, with a frozen version 1 *)
let test_cli () =
  let path, migration = frozen_shop ~invariants reopened in
  let code, out, err =
    Test_util.run [ "migrate"; "check"; "--format"; "json"; migration; "--system"; path ]
  in
  Alcotest.(check int) ("broken: " ^ err) 1 code;
  Alcotest.(check bool) "the finding" true (Test_util.contains "S-90" out);
  Alcotest.(check bool) "in the system file" true (Test_util.contains "shop.system" out);
  Out_channel.with_open_bin migration (fun oc -> output_string oc carried);
  let code, _, err = Test_util.run [ "migrate"; "check"; migration; "--system"; path ] in
  Alcotest.(check int) ("kept: " ^ err) 0 code

let () =
  Alcotest.run "system-migration"
    [
      ( "migrate",
        [
          Alcotest.test_case "a migration that keeps the invariants" `Quick test_kept;
          Alcotest.test_case "a migration that breaks one" `Quick test_broken;
          Alcotest.test_case "members the proof does not track" `Quick test_untracked_members;
          Alcotest.test_case "the system imports another version" `Quick test_wrong_version;
          Alcotest.test_case "through the CLI" `Quick test_cli;
        ] );
    ]
