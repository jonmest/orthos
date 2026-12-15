(* [orthos verify file.system --trace t.json]: replaying a trace of a
   system, one instance per member it records *)

open System_fixtures
open Ears.Finding

(* --- Traces of the shop: a hub, groups, and items in groups --- *)

let hub ?(level = 0) status = Printf.sprintf {|"hub": {"status": "%s", "level": %d}|} status level
let group ?(size = 0) key = Printf.sprintf {|"%s": {"status": "Active", "size": %d}|} key size

let item ?(group = "G") ?(closed = false) key =
  Printf.sprintf {|"%s": {"status": "Live", "group": "%s", "seen": 0, "closed": %b}|} key group
    closed

let state ?meta ?(groups = []) ?(items = []) hub =
  Printf.sprintf {|{%s%s, "groups": {%s}, "items": {%s}}|}
    (match meta with Some m -> Printf.sprintf {|"#meta": %s, |} m | None -> "")
    hub (String.concat ", " groups) (String.concat ", " items)

let system_event ?(params = "{}") name =
  Printf.sprintf {|{"event": "%s", "params": %s}|} name params

let trace states = Printf.sprintf {|{"states": [%s]}|} (String.concat ",\n" states)

(* A group, two items in it, a raise of the hub's level (its own event), a
   grown group (a member's own event), then the hub closes with every item *)
let lifecycle ?(closed_b = true) () =
  [
    state (hub "Open");
    state ~meta:(system_event "MakeGroup" ~params:{|{"g": "G"}|}) ~groups:[ group "G" ] (hub "Open");
    state
      ~meta:(system_event "AddItem" ~params:{|{"id": "A", "g": "G"}|})
      ~groups:[ group "G" ]
      ~items:[ item "A" ]
      (hub "Open");
    state
      ~meta:(system_event "AddItem" ~params:{|{"id": "B", "g": "G"}|})
      ~groups:[ group "G" ]
      ~items:[ item "A"; item "B" ]
      (hub "Open");
    state ~meta:{|{"event": "Raise", "component": "hub"}|}
      ~groups:[ group "G" ]
      ~items:[ item "A"; item "B" ]
      (hub ~level:1 "Open");
    state ~meta:{|{"event": "Grow", "component": "groups", "key": "G"}|}
      ~groups:[ group ~size:1 "G" ]
      ~items:[ item "A"; item "B" ]
      (hub ~level:1 "Open");
    state ~meta:(system_event "Close")
      ~groups:[ group ~size:1 "G" ]
      ~items:[ item ~closed:true "A"; item ~closed:closed_b "B" ]
      (hub ~level:1 "Closed");
  ]

let both_closed = "\n[S-92] Every i, j in items shall have i.closed == j.closed.\n"

let verify ?(invariants = invariants ^ both_closed) states =
  let path = shop ~invariants () in
  match checked path with
  | Some checked, _ ->
      System.Replay.verify ~system_file:path ~trace_file:"t.json" checked (trace states)
  | None, fs -> Alcotest.failf "the shop does not check:\n%s" (show fs)

let findings = function
  | Ok (_ : System.Replay.summary) -> []
  | Error located -> List.map (fun (l : Ears.Report.located) -> l.finding) located

let of_kind kind r = List.filter (fun f -> f.kind = kind) (findings r)

let test_valid () =
  match verify (lifecycle ()) with
  | Ok { states; steps; members } ->
      Alcotest.(check (list int)) "counts" [ 7; 6; 3 ] [ states; steps; members ]
  | Error _ as r -> Alcotest.failf "expected the trace to replay:\n%s" (show (findings r))

(* B misses the hub's close: the broadcast is torn, and the invariants of
   one item and of two items both break in the state it leaves *)
let test_torn_broadcast () =
  let r = verify (lifecycle ~closed_b:false ()) in
  (match of_kind TraceTornBroadcast r with
  | [ f ] ->
      Alcotest.(check (list string)) "the rule" [ "S-30" ] f.rule_ids;
      Alcotest.(check bool) "the member" true (Test_util.contains {|items["B"]|} f.message);
      Alcotest.(check bool)
        "the step" true
        (f.trace = Some (At_step { from_state = 5; to_state = 6 }))
  | fs -> Alcotest.failf "expected one torn broadcast, got:\n%s" (show fs));
  let broken = List.concat_map (fun f -> f.rule_ids) (of_kind TraceInvariantViolation r) in
  Alcotest.(check (list string)) "invariants" [ "S-90"; "S-92"; "S-92" ] broken;
  Alcotest.(check int) "nothing else" 4 (List.length (findings r))

(* A group created with a size the spec does not give it *)
let test_illegal_step () =
  let states =
    [
      state (hub "Open");
      state
        ~meta:(system_event "MakeGroup" ~params:{|{"g": "G"}|})
        ~groups:[ group ~size:5 "G" ]
        (hub "Open");
    ]
  in
  match of_kind TraceIllegalTransition (verify states) with
  | [ f ] ->
      Alcotest.(check (list string)) "the rule" [ "S-10" ] f.rule_ids;
      Alcotest.(check bool)
        "the field" true
        (Test_util.contains {|groups["G"].size is 5, where the spec gives 0|} f.message)
  | fs -> Alcotest.failf "expected one illegal step, got:\n%s" (show fs)

(* A step no rule takes: closing a closed hub changes nothing *)
let test_refused_step () =
  let states =
    [
      state (hub "Open");
      state ~meta:(system_event "Close") (hub "Closed");
      state ~meta:(system_event "Close") (hub ~level:1 "Closed");
    ]
  in
  match of_kind TraceIllegalTransition (verify states) with
  | [ f ] ->
      Alcotest.(check (list string)) "no rule" [] f.rule_ids;
      Alcotest.(check bool)
        "says so" true
        (Test_util.contains "no rule changes the state on Close" f.message)
  | fs -> Alcotest.failf "expected one illegal step, got:\n%s" (show fs)

(* An item in a group that does not exist *)
let test_parent_link () =
  let states =
    [
      state (hub "Open");
      state
        ~meta:(system_event "MakeGroup" ~params:{|{"g": "G"}|})
        ~groups:[ group "G" ]
        (hub "Open");
      state
        ~meta:(system_event "AddItem" ~params:{|{"id": "A", "g": "G"}|})
        ~groups:[ group "G" ]
        ~items:[ item ~group:"Z" "A" ]
        (hub "Open");
    ]
  in
  match of_kind TraceInvariantViolation (verify states) with
  | f :: _ -> Alcotest.(check (list string)) "the link" [ "items.group" ] f.rule_ids
  | [] -> Alcotest.fail "expected a broken parent link"

let test_not_initial () =
  let states = [ state ~groups:[ group "G" ] (hub ~level:3 "Closed") ] in
  Alcotest.(check int)
    "the hub and the group" 3
    (List.length (of_kind TraceNotInitial (verify states)))

let test_invalid () =
  let expect what states sub =
    match findings (verify states) with
    | [ f ] when f.kind = InvalidTrace ->
        Alcotest.(check bool) (what ^ ": " ^ f.message) true (Test_util.contains sub f.message)
    | fs -> Alcotest.failf "%s: expected one invalid-trace finding, got:\n%s" what (show fs)
  in
  expect "a missing event" [ state (hub "Open"); state (hub "Open") ] "has no #meta.event";
  expect "an unknown state" [ state (hub "Ajar") ] "Ajar is not a state of Hub";
  expect "an unknown component"
    [ {|{"hub": {"status": "Open", "level": 0}, "carts": {}}|} ]
    "carts is not a component";
  expect "a payload field out of its state"
    [ state ~groups:[ {|"G": {"status": "Active", "size": 0, "frozen_level": 1}|} ] (hub "Open") ]
    "has a field frozen_level";
  expect "an unknown param"
    [ state (hub "Open"); state ~meta:(system_event "Close" ~params:{|{"x": 1}|}) (hub "Closed") ]
    "has no param x"

(* Through the CLI: the exit status and the finding's kind *)
let test_cli () =
  let path = shop () in
  let file = Filename.concat (Filename.dirname path) "t.json" in
  Out_channel.with_open_bin file (fun oc -> output_string oc (trace (lifecycle ())));
  let code, _, err = Test_util.run [ "verify"; path; "--trace"; file ] in
  Alcotest.(check int) "valid" 0 code;
  Alcotest.(check bool) "says so" true (Test_util.contains "3 members" err);
  Out_channel.with_open_bin file (fun oc -> output_string oc (trace (lifecycle ~closed_b:false ())));
  let code, out, _ = Test_util.run [ "verify"; "--format"; "json"; path; "--trace"; file ] in
  Alcotest.(check int) "torn" 1 code;
  Alcotest.(check bool) "the kind" true (Test_util.contains "trace-torn-broadcast" out)

(* Caps count the recorded members: two live items in one group break a
   cap of one per group, not a cap of two in the whole shop *)
let test_caps () =
  let caps =
    invariants
    ^ {|
[S-93] The system shall have count(i in items where i.status == Item::Live) <= 2.
[S-94] Every g in groups shall have count(i in items on g where i.status == Item::Live) <= 1.
|}
  in
  let broken = of_kind TraceInvariantViolation (verify ~invariants:caps (lifecycle ())) in
  Alcotest.(check (list (list string)))
    "only the cap per group" [ [ "S-94" ] ]
    (List.sort_uniq compare (List.map (fun f -> f.rule_ids) broken));
  match broken with
  | f :: _ ->
      Alcotest.(check bool) "first in state #3" true (Test_util.contains "state #3" f.message);
      Alcotest.(check bool)
        "names both items and the group" true
        (Test_util.contains "items[\"A\"]" f.message
        && Test_util.contains "items[\"B\"]" f.message
        && Test_util.contains "on groups[\"G\"]" f.message)
  | [] -> Alcotest.fail "expected S-94 to break"

let () =
  Alcotest.run "system-replay"
    [
      ( "replay",
        [
          Alcotest.test_case "a valid trace" `Quick test_valid;
          Alcotest.test_case "a torn broadcast" `Quick test_torn_broadcast;
          Alcotest.test_case "a step the rules do not give" `Quick test_illegal_step;
          Alcotest.test_case "a step no rule takes" `Quick test_refused_step;
          Alcotest.test_case "a broken parent link" `Quick test_parent_link;
          Alcotest.test_case "a first state that is not initial" `Quick test_not_initial;
          Alcotest.test_case "an invalid trace" `Quick test_invalid;
          Alcotest.test_case "caps" `Quick test_caps;
          Alcotest.test_case "through the CLI" `Quick test_cli;
        ] );
    ]
