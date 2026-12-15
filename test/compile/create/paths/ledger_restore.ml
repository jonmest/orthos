(* The generated [encode] and [restore] for paths/ledger.orthos: Sets, Int-
   and String-keyed Maps and a sub-machine Map round-trip, and every
   unreadable element is reported with its path. *)

open Ledger

let errors (record : Persisted.t) change =
  match record.Persisted.state with
  | None -> failwith "encode wrote no state"
  | Some raw -> (
      match restore { record with Persisted.state = Some (change raw) } with
      | Ok _ -> failwith "an invalid record was accepted"
      | Error errors -> errors)

let check what expected actual = if expected <> actual then failwith what

let () =
  let initial =
    {
      Persisted.spec = Some Spec.name;
      version = Some Spec.version;
      hash = Some Spec.hash;
      state =
        Some
          {
            Raw.status = Some "Open";
            total = Some 12;
            note = Some "n";
            tags = Some [ "a"; "x" ];
            amounts = Some [ (3, 7); (-1, 0) ];
            owners = Some [ ("a", "bob") ];
            kids = Some [ ("a", "Active"); ("b", "Idle") ];
          };
    }
  in
  let state =
    match restore initial with
    | Ok restored -> restored.Restored.state
    | Error _ -> failwith "initial restore refused"
  in
  let record = encode state in
  (match restore record with
  | Ok restored -> check "round trip" state restored.Restored.state
  | Error _ -> failwith "the encoded state was refused");
  check "duplicate element"
    [ Bad_field { field = "state.tags[1]"; expected = "Set<String> without duplicates" } ]
    (errors record (fun raw -> { raw with Raw.tags = Some [ "a"; "a" ] }));
  check "duplicate key and unknown status"
    [
      Bad_field { field = "state.amounts[3]"; expected = "Map<Int, Int> without duplicate keys" };
      Bad_field { field = "state.kids[a]"; expected = "Kid" };
    ]
    (errors record (fun raw ->
         { raw with Raw.amounts = Some [ (3, 1); (3, 2) ]; kids = Some [ ("a", "Gone") ] }));
  check "invariant" [ Invariant "LG-01" ]
    (errors record (fun raw -> { raw with Raw.total = Some (-1) }))
