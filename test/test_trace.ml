(* Delta traces: a counterexample shows its initial state in full, then per
   step only the fields that changed. The JSON form is unchanged. *)

open Ears.Finding

let initial = [ ("status", State "Pending"); ("attempts", Int 0); ("tags", Set []) ]

(* Pay enters Paid, whose state-scoped [receipt] appears; Ping is ignored
   and changes nothing; Refund leaves Paid, so [receipt] disappears *)
let paid = [ ("status", State "Paid"); ("attempts", Int 1); ("tags", Set []); ("receipt", Int 7) ]
let refunded = [ ("status", State "Refunded"); ("attempts", Int 1); ("tags", Set []) ]

let path =
  {
    config = [ ("max_attempts", Int 3) ];
    initial;
    steps =
      [
        {
          event = "Pay";
          params = [ ("amount", Int 5) ];
          outcome = Transitioned "P-01";
          commands = [ { command = "Charge"; args = [ ("amount", Int 5) ] } ];
          calls = [ { fn = "fee"; args = [ Int 5 ]; result = Int 1 } ];
          state = paid;
        };
        {
          event = "Ping";
          params = [];
          outcome = Ignored "P-09";
          commands = [];
          calls = [];
          state = paid;
        };
        {
          event = "Refund";
          params = [];
          outcome = Transitioned "P-03";
          commands = [];
          calls = [];
          state = refunded;
        };
      ];
  }

let changes ~before ~after = List.map string_of_field_change (field_changes ~before ~after)

let test_changed_fields_only () =
  Alcotest.(check (list string))
    "status first, unchanged omitted, entered field included"
    [ "status: Pending -> Paid"; "attempts: 0 -> 1"; "receipt: (absent) -> 7" ]
    (changes ~before:initial ~after:paid)

let test_status_first () =
  (* The status leads even when the witness lists it later *)
  Alcotest.(check (list string))
    "status first" [ "status: A -> B"; "n: 1 -> 2" ]
    (changes
       ~before:[ ("n", Int 1); ("status", State "A") ]
       ~after:[ ("n", Int 2); ("status", State "B") ])

let test_no_change () =
  Alcotest.(check (list string)) "identical states" [] (changes ~before:paid ~after:paid)

let test_leaving_state () =
  Alcotest.(check (list string))
    "a state-scoped field the next state no longer holds"
    [ "status: Paid -> Refunded"; "receipt: 7 -> (absent)" ]
    (changes ~before:paid ~after:refunded)

let test_collections () =
  Alcotest.(check (list string))
    "a set that grows" [ "tags: {} -> {\"a\"}" ]
    (changes ~before:[ ("tags", Set []) ] ~after:[ ("tags", Set [ String "a" ]) ])

let test_format_counterexample () =
  Alcotest.(check string)
    "delta trace"
    (String.concat "\n"
       [
         "  counterexample (3 steps from the initial state):";
         "    config: max_attempts = 3";
         "    0. initial: status = Pending, attempts = 0, tags = {}";
         "    1. Pay(amount = 5) [P-01]";
         "         call fee(5) = 1";
         "         status: Pending -> Paid";
         "         attempts: 0 -> 1";
         "         receipt: (absent) -> 7";
         "         emit Charge(5)";
         "    2. Ping [ignored by P-09]";
         "         (no state change)";
         "    3. Refund [P-03]";
         "         status: Paid -> Refunded";
         "         receipt: 7 -> (absent)";
       ])
    (format_counterexample path)

let test_initial_status_first () =
  let path = { config = []; initial = [ ("n", Int 0); ("status", State "Idle") ]; steps = [] } in
  Alcotest.(check string)
    "initial state only"
    "  counterexample (0 steps from the initial state):\n    0. initial: status = Idle, n = 0"
    (format_counterexample path)

let test_finding_text () =
  let f =
    make ~counterexample:path ~other_order:path Error InvariantViolation [ "P-03" ] "broken"
  in
  let text = format_finding f in
  List.iter
    (fun sub -> Alcotest.(check bool) sub true (Test_util.contains sub text))
    [
      "error[invariant-violation] P-03: broken";
      "  counterexample (3 steps from the initial state):\n";
      "  other order (the last two events swapped, from the state before them):\n";
      "    2. Ping [ignored by P-09]\n         (no state change)";
    ]

(* Machine consumers keep the JSON they had: the initial state in full and
   per step the fields whose value is new, and the names of the fields a step
   no longer has *)
let test_json_unchanged () =
  let json = Ears.Report.counterexample_json path in
  let open Yojson.Safe.Util in
  let names w = w |> to_list |> List.map (fun f -> f |> member "name" |> to_string) in
  Alcotest.(check (list string)) "keys" [ "config"; "initial"; "steps" ] (keys json);
  Alcotest.(check (list string))
    "initial" [ "status"; "attempts"; "tags" ]
    (json |> member "initial" |> names);
  let steps = json |> member "steps" |> to_list in
  Alcotest.(check (list string))
    "step keys"
    [ "event"; "params"; "outcome"; "rule"; "commands"; "changes"; "calls" ]
    (keys (List.hd steps));
  Alcotest.(check (list (list string)))
    "changes"
    [ [ "status"; "attempts"; "receipt" ]; []; [ "status" ] ]
    (List.map (fun s -> s |> member "changes" |> names) steps);
  Alcotest.(check (list (list string)))
    "removed, only on a step that removes a field" [ []; []; [ "receipt" ] ]
    (List.map
       (fun s ->
         match s |> member "removed" with
         | `Null -> []
         | removed -> removed |> to_list |> List.map to_string)
       steps)

let () =
  Alcotest.run "trace"
    [
      ( "field changes",
        [
          Alcotest.test_case "changed fields only" `Quick test_changed_fields_only;
          Alcotest.test_case "status first" `Quick test_status_first;
          Alcotest.test_case "no change" `Quick test_no_change;
          Alcotest.test_case "leaving a state" `Quick test_leaving_state;
          Alcotest.test_case "collections" `Quick test_collections;
        ] );
      ( "text",
        [
          Alcotest.test_case "delta trace" `Quick test_format_counterexample;
          Alcotest.test_case "initial state" `Quick test_initial_status_first;
          Alcotest.test_case "in a finding" `Quick test_finding_text;
        ] );
      ("json", [ Alcotest.test_case "unchanged" `Quick test_json_unchanged ]);
    ]
