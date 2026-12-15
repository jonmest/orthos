(* The generated named and range types of paths/meter.orthos: [of_int]
   checks the range, [parse_event] and [restore] refuse a value outside
   it, and the step builds only values in range. *)

let percent n =
  match Meter.Percent.of_int n with Ok p -> p | Error e -> failwith ("Percent.of_int: " ^ e)

let count n =
  match Meter.Count.of_int n with Ok c -> c | Error e -> failwith ("Count.of_int: " ^ e)

let () =
  let open Meter in
  (* The checked constructor *)
  (match Percent.of_int 101 with
  | Error "Percent (0..100)" -> ()
  | Ok _ | Error _ -> failwith "Percent.of_int accepts 101");
  assert (Result.is_error (Percent.of_int (-1)));
  assert ((percent 100 :> int) = 100);
  assert (Result.is_error (Count.of_int (-1)));
  let config =
    match configure ~cap:(percent 50) with
    | Ok config -> config
    | Error _ -> failwith "configure refuses a valid cap"
  in
  let state =
    match
      create ~pct:(percent 0) ~hits:(count 0) ~order:(OrderId.of_string "o-1")
        ~owner:(UserId.of_string "u-1") config
    with
    | Ok state -> state
    | Error _ -> failwith "create refuses valid field values"
  in
  (* parse_event refuses a param outside its range, with the range *)
  let bump by = { Raw_event.tag = "Bump"; fields = [ ("by", Raw_event.Int by) ] } in
  (match parse_event (bump 101) with
  | Error errors
    when errors = [ Event_error.Bad_field { field = "by"; expected = "Percent (0..100)" } ] ->
      ()
  | Ok _ | Error _ -> failwith "parse_event accepts by = 101");
  let by30 =
    match parse_event (bump 30) with
    | Ok event -> event
    | Error _ -> failwith "parse_event refuses by = 30"
  in
  let active =
    state_of_outcome
      (step state (Open { order = OrderId.of_string "o-2"; owner = UserId.of_string "u-2" }) config)
  in
  assert ((order active :> string) = "o-2");
  let bumped =
    match step active by30 config with
    | Transitioned { rule = "M-02"; state; _ } -> state
    | Transitioned _ | Rejected _ | Ignored _ | Unhandled _ -> failwith "a Bump under the cap"
  in
  assert ((pct bumped :> int) = 30 && (hits bumped :> int) = 1);
  (match step bumped by30 config with
  | Rejected { rule = "M-03"; _ } -> ()
  | Transitioned _ | Rejected _ | Ignored _ | Unhandled _ -> failwith "a Bump over the cap");
  (* restore refuses a stored value outside its range *)
  let record = encode bumped in
  (match restore record config with
  | Ok { Restored.state; _ } when state = bumped -> ()
  | Ok _ | Error _ -> failwith "restore refuses the encoded state");
  let tampered =
    match record.Persisted.state with
    | Some raw -> { record with Persisted.state = Some { raw with Raw.pct = Some 101 } }
    | None -> failwith "encode wrote no state"
  in
  match restore tampered config with
  | Error errors when errors = [ Bad_field { field = "state.pct"; expected = "Percent (0..100)" } ]
    ->
      ()
  | Ok _ | Error _ -> failwith "restore accepts pct = 101"
