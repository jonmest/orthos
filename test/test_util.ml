(* Helpers for tests that run the orthos command on temporary specs *)

let contains sub s =
  let n = String.length sub and m = String.length s in
  let rec at i = i + n <= m && (String.sub s i n = sub || at (i + 1)) in
  at 0

(* The position of the first [sub] in [s] *)
let index_of sub s =
  let n = String.length sub in
  let rec go i =
    if i + n > String.length s then invalid_arg ("Test_util.index_of: no " ^ sub)
    else if String.sub s i n = sub then i
    else go (i + 1)
  in
  go 0

let orthos = "../bin/main.exe"
let read_all path = In_channel.with_open_bin path In_channel.input_all

(* The exit status, stdout and stderr of orthos run with [args] *)
let run args =
  let out = Filename.temp_file "orthos_test" ".out"
  and err = Filename.temp_file "orthos_test" ".err" in
  let code = Sys.command (Filename.quote_command orthos ~stdout:out ~stderr:err args) in
  (code, read_all out, read_all err)

let temp_file ~suffix content =
  let path = Filename.temp_file "orthos_test" suffix in
  Out_channel.with_open_bin path (fun oc -> output_string oc content);
  path

let temp_spec source = temp_file ~suffix:".orthos" source

(* Fixtures and helpers shared by the spec tests *)

open Ears.Finding
open Lint.Z3_check

let parse_string s =
  match Ears.Parse.spec_of_string s with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

let contains_substring ~sub s = contains sub s
let show_findings fs = List.map format_finding fs |> String.concat "\n"

let expect_no_errors fs =
  match errors fs with
  | [] -> ()
  | errs -> Alcotest.failf "Unexpected errors:\n%s" (show_findings errs)

let expect_no_findings fs =
  if fs <> [] then Alcotest.failf "Expected no findings, got:\n%s" (show_findings fs)

(* The single finding of [kind], failing if there are none or several *)
let the_finding kind fs =
  match List.filter (fun f -> f.kind = kind) fs with
  | [ f ] -> f
  | found ->
      Alcotest.failf "Expected exactly one %s finding, got %d:\n%s" (string_of_kind kind)
        (List.length found) (show_findings fs)

let sorted_ids f = List.sort String.compare f.rule_ids
let examples_dir = "../examples"

(* Every spec under examples/, as a path relative to [examples_dir] *)
let example_specs () =
  let rec walk rel =
    let dir = Filename.concat examples_dir rel in
    Sys.readdir dir |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun name ->
        let rel = if rel = "" then name else Filename.concat rel name in
        if Sys.is_directory (Filename.concat examples_dir rel) then walk rel
        else if Filename.check_suffix name ".orthos" then [ rel ]
        else [])
  in
  walk ""

let parse_file path =
  match Ears.Parse.spec_of_file path with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:path e)

let witness_value f name =
  match f.witness with
  | Some w -> (
      match List.assoc_opt name w with
      | Some v -> v
      | None -> Alcotest.failf "witness has no %s: %s" name (format_finding f))
  | None -> Alcotest.failf "finding has no witness: %s" (format_finding f)

let value = Alcotest.testable (Fmt.of_to_string string_of_value) ( = )

(* Several rules for one event (BUG-04), rule IDs that collide after
   normalization or with fixed/built-in names, and a Map field. *)
let multi_rule_wizard_src =
  {|
domain Wizard {
  entity Wizard { answers: Map<String, Int> }
  states { First, Second, Third }
  initial First
  events { Next, GoBack, Answer(q: String, a: Int) }
  commands { Save }
}

[WIZ-01] When Next() occurs, if status == First,
         the system shall transition to Second.
[WIZ-02] When Next() occurs, if status == Second,
         the system shall transition to Third and emit Save.
[WIZ-03] When GoBack() occurs, if status == Second,
         the system shall transition to First.
[WIZ-04] When GoBack() occurs, if status == Third,
         the system shall transition to Second.
[WIZ-05] When Answer(q, a) occurs, if status == First and a > 0,
         the system shall transition to First
         and set answers = put(answers, q, a).
[WIZ_05] When Answer(q, a) occurs, if status == Second and a > 0,
         the system shall transition to Second.
[INV] While in First, a Wizard shall not emit Save.
[GET] While in Second, a Wizard shall not emit Save.
|}

let escrow_spec_src =
  {|
domain Escrow {
  entity Escrow {
    amount: Int,
    fee: Int,
    kyc_verified: Bool,
    dispute_open: Bool
  }
  states { Created, Funded, Released, Disputed, Refunded, Cancelled }
  initial Created
  events { Fund(deposit_amount: Int), Release(approval_code: Int) }
  commands {
    TransferToSeller,
    RefundBuyer,
    ReserveFunds,
    PersistState,
    EmitAuditLog
  }
}

[ESC-01] Every Escrow shall have amount >= 100.
[ESC-02] Every Escrow shall have fee >= 0 and fee < amount.
[ESC-07] While in Created, an Escrow shall not emit TransferToSeller, RefundBuyer.
[ESC-11] When Fund(deposit_amount) occurs,
         if status == Created and deposit_amount == amount and kyc_verified,
         the system shall transition to Funded
         and emit ReserveFunds, PersistState, EmitAuditLog.
[ESC-12] When Release(approval_code) occurs,
         if status == Funded and kyc_verified and (not dispute_open) and approval_code > 0,
         the system shall transition to Released
         and emit TransferToSeller, PersistState, EmitAuditLog.
|}

(* A parent spec holding sub-machines imported as Sub, with a scalar one
   and a map of them, and the imported spec. *)
let sub_machine_parent_src =
  {|
import "./sub.orthos" as Sub

domain Parent {
  entity Parent { main: Sub, subs: Map<String, Sub> }
  states { Ready, Idle }
  initial Ready
  events { Start(id: String), Force(s: Sub) }
  commands { }
}

[R-1] When Start(id) occurs,
      if id in subs and subs[id]->status == Sub::Idle,
      the system shall stay in Ready
      and set subs = set_status(subs, id, Sub::Running).
[R-2] When Force(s) occurs, if status == Ready,
      the system shall stay in Ready
      and set main = s.
[R-3] Every Parent shall have not ("x" in subs) or subs["x"]->status == Sub::Running.
|}

let sub_machine_child_src =
  {|
domain Sub {
  entity Job { tries: Int }
  states { Idle, Running }
  initial Idle where tries == 0
  events { Go }
  commands { }
}

[S-1] When Go() occurs, if status == Idle,
      the system shall transition to Running.
|}

let payment_with_rules rules =
  {|
domain Payment {
  entity Payment { amount: Int, note: String }
  states { Pending, Authorized, Captured }
  initial Pending
  events { Capture(req_amount: Int), Annotate(text: String) }
  commands { PersistState, NotifySettlement(amount: Int) }
}
|}
  ^ rules

let typecheck ?imported_specs src = Ears.Typecheck.check ?imported_specs (parse_string src)
let type_errors ?imported_specs src = errors (typecheck ?imported_specs src)

(* The single error of [kind]; also checks that Z3 did not run *)
let the_type_error kind src =
  let fs = check_spec (parse_string src) in
  Alcotest.(check bool) "has errors" true (has_errors fs);
  Alcotest.(check bool) "only type checker findings" true (fs = typecheck src);
  let f = the_finding kind fs in
  Alcotest.(check bool) "is error" true (f.severity = Error);
  f

let check_message f sub =
  if not (contains_substring ~sub f.message) then
    Alcotest.failf "expected message containing %S, got: %s" sub (format_finding f)

(* A wallet whose Deposit is fully specified: valid deposits transition,
   non-positive ones are rejected, deposits while Closed are ignored *)
let wallet_with_rules rules =
  Printf.sprintf
    {|
domain Wallet {
  entity Wallet { balance: Int }
  states { Open, Closed }
  initial Open
  terminal Closed
  events { Deposit(amt: Int), Close }
  commands { PersistState }
}

[W-01] Every Wallet shall have balance >= 0.
[W-02] When Deposit(amt) occurs,
       if status == Open and amt > 0,
       the system shall stay in Open
       and set balance = balance + amt
       and emit PersistState.
[W-03] When Close occurs, if status == Open,
       the system shall transition to Closed.
%s
|}
    rules

(* An ITF trace of [Counter] states with the given [n] values *)
let counter_trace ns =
  let state n =
    Printf.sprintf
      {|{ "current": { "status": "Open", "n": { "#bigint": "%d" } }, "lastEmitted": [] }|} n
  in
  Printf.sprintf {|{ "states": [ %s ] }|} (String.concat ", " (List.map state ns))

let json_report args =
  let code, out, err = run (args @ [ "--format"; "json" ]) in
  Alcotest.(check string) "nothing but the report is printed" "" err;
  (code, Yojson.Safe.from_string out)

module J = Yojson.Safe.Util

let findings_of report = J.(report |> member "findings" |> to_list)
let strings json = J.(json |> to_list |> List.map to_string)
let ints json = J.(json |> to_list |> List.map to_int)

let finding_of_kind report kind =
  match
    List.find_opt (fun f -> J.(f |> member "kind" |> to_string) = kind) (findings_of report)
  with
  | Some f -> f
  | None -> Alcotest.failf "no %s finding in %s" kind (Yojson.Safe.to_string report)

(* The counterexample as an ITF trace, for the trace evaluator: an
   independent semantics of the spec to check BMC paths against *)
let itf_of_counterexample (c : counterexample) =
  let rec json : value -> Yojson.Basic.t = function
    | Int n -> `Int n
    | Bool b -> `Bool b
    | String s | State s | Opaque s -> `String s
    | Enum (e, v) -> `String (e ^ "::" ^ v)
    | Set members -> `List (List.map json members)
    | Map entries ->
        `Assoc
          (List.map
             (fun (k, v) ->
               ((match k with String s | State s | Opaque s -> s | k -> string_of_value k), json v))
             entries)
  in
  let state w emitted =
    `Assoc
      [
        ("current", `Assoc (List.map (fun (name, v) -> (name, json v)) w));
        ("lastEmitted", `List (List.map (fun e -> `String e.command) emitted));
      ]
  in
  Yojson.Basic.to_string
    (`Assoc
       [
         ( "states",
           `List
             (state c.initial [] :: List.map (fun (st : step) -> state st.state st.commands) c.steps)
         );
       ])

let the_counterexample f =
  match f.counterexample with
  | Some c -> c
  | None -> Alcotest.failf "finding has no counterexample: %s" (format_finding f)

let outcomes (c : counterexample) =
  List.map (fun (st : step) -> st.event ^ " -> " ^ string_of_step_outcome st.outcome) c.steps

let final_value (c : counterexample) name =
  let last = match List.rev c.steps with st :: _ -> st.state | [] -> c.initial in
  List.assoc name last
