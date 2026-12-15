(* State-scoped fields (LANG-01): fields declared in a state's payload
   exist only in that state. The type checker scopes their reads and
   writes; the checks encode them as ordinary fields that mean nothing
   outside their states; the generated code makes them variant fields. *)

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

let no_errors fs =
  match errors fs with [] -> () | errs -> Alcotest.failf "unexpected errors:\n%s" (show errs)

let has_message sub f =
  if not (contains sub f.message) then
    Alcotest.failf "expected a message containing %S, got: %s" sub (format_finding f)

let typecheck src = Ears.Typecheck.check (parse_string src)

(* A payment whose authorization code exists from authorization to
   capture, and whose capture and refund IDs exist only once captured or
   refunded *)
let header_with ?(defs = "") () =
  {|
domain Payment {
  entity Payment { amount: Int }
  states {
    Pending,
    Authorized { auth_code: String },
    Captured { auth_code: String, capture_id: String },
    Refunded { refund_id: String }
  }
  initial Pending where amount > 0
  terminal Refunded
  events { Authorize(code: String), Capture(id: String), Refund(id: String), Void, Touch }
  commands { Charge(code: String), Audit(id: String) }
|}
  ^ defs ^ "\n}\n"

let header = header_with ()

let payment_rules =
  {|
[P-01] Every Payment shall have amount > 0.
[P-02] While in Captured, Payment shall have capture_id != "".
[P-03] When Authorize(code) occurs, if status == Pending and code != "",
       the system shall transition to Authorized and set auth_code = code.
[P-04] When Capture(id) occurs, if status == Authorized and id != "",
       the system shall transition to Captured and set capture_id = id
       and emit Charge(auth_code).
[P-05] When Refund(id) occurs, if status == Captured and id != "",
       the system shall transition to Refunded and set refund_id = id
       and emit Audit(capture_id).
[P-06] When Void occurs, if status == Authorized,
       the system shall transition to Pending.
[P-07] When Touch occurs, if status == Authorized,
       the system shall stay and set auth_code = "touched".
|}

let payment = header ^ payment_rules

(* --- Parsing --- *)

let test_parse () =
  let spec = parse_string payment in
  Alcotest.(check (list string))
    "states"
    [ "Pending"; "Authorized"; "Captured"; "Refunded" ]
    spec.states;
  Alcotest.(check (list string))
    "states with payloads"
    [ "Authorized"; "Captured"; "Refunded" ]
    (List.map fst spec.payloads);
  Alcotest.(check (list string))
    "flat fields"
    [ "status"; "amount"; "auth_code"; "capture_id"; "refund_id" ]
    (List.map fst spec.fields);
  Alcotest.(check (list string))
    "entity fields" [ "status"; "amount" ]
    (List.map fst (entity_fields spec));
  Alcotest.(check (list string))
    "where auth_code exists" [ "Authorized"; "Captured" ] (field_states spec "auth_code");
  Alcotest.(check (list string))
    "Captured's fields"
    [ "status"; "amount"; "auth_code"; "capture_id" ]
    (List.map fst (fields_in spec "Captured"));
  no_errors (typecheck payment)

(* A spec without payloads hashes as it did before payloads existed *)
let test_hash_unchanged () =
  let plain = parse_string (header ^ "") in
  let without = { plain with payloads = []; fields = entity_fields plain } in
  Alcotest.(check bool)
    "the payload is part of the hash" true
    (Ears.Spec_hash.hash plain <> Ears.Spec_hash.hash without);
  Alcotest.(check bool)
    "no payloads entry without payloads" false
    (contains "payloads" (Ears.Spec_hash.canonical without))

(* --- Scope errors --- *)

let rules_error kind rules = the kind (errors (typecheck (header ^ rules)))

let test_read_out_of_state () =
  let f = rules_error FieldOutOfState {|[P-09] Every Payment shall have capture_id != "".|} in
  has_message "field capture_id exists only in Captured" f;
  has_message "While in S" f;
  Alcotest.(check (option int)) "line" (Some 16) f.line;
  let f =
    rules_error FieldOutOfState {|[P-09] While in Authorized, Payment shall have capture_id != "".|}
  in
  has_message "evaluated in Authorized" f;
  (* The guard must pin the state with a top-level conjunct *)
  let f =
    rules_error FieldOutOfState
      {|[P-09] When Touch occurs, if status == Authorized or auth_code != "",
       the system shall stay.|}
  in
  has_message "does not pin the state" f;
  Alcotest.(check (list string)) "rule" [ "P-09" ] f.rule_ids;
  (* Through a predicate, checked where it is called *)
  let src =
    header_with ~defs:{|  define coded() = auth_code != ""|} ()
    ^ {|
[P-09] When Touch occurs, if coded(), the system shall stay.
[P-10] When Void occurs, if status == Authorized and coded(), the system shall stay.
|}
  in
  let f = the FieldOutOfState (errors (typecheck src)) in
  Alcotest.(check (list string)) "only the unpinned call" [ "P-09" ] f.rule_ids;
  (* The initial predicate is evaluated in the initial state *)
  let src =
    Str.global_replace
      (Str.regexp_string "initial Pending where amount > 0")
      "initial Pending where amount > 0 and auth_code == \"\"" payment
  in
  has_message "evaluated in Pending" (the FieldOutOfState (errors (typecheck src)))

let test_write_out_of_state () =
  let f =
    rules_error FieldOutOfState
      {|[P-09] When Touch occurs, if status == Captured, the system shall transition to Refunded
       and set refund_id = "r", capture_id = "c".|}
  in
  has_message "sets field capture_id, which exists only in Captured, but it leads to Refunded" f;
  let f =
    rules_error FieldOutOfState
      {|[P-09] When Touch occurs, the system shall stay and set auth_code = "".|}
  in
  has_message "stays in whatever state it fires in" f

let test_missing_field () =
  (* Authorized has no capture_id to carry *)
  let f =
    rules_error MissingStateField
      {|[P-09] When Capture(id) occurs, if status == Authorized, the system shall transition to Captured.|}
  in
  has_message "enters Captured but does not set its field capture_id" f;
  has_message "Authorized has no field capture_id" f;
  (* Without a pinned source, nothing carries *)
  let fs =
    errors
      (typecheck
         (header
        ^ {|[P-09] When Capture(id) occurs, if id != "", the system shall transition to Captured
       and set capture_id = id.|}
         ))
  in
  has_message "does not pin a source state" (the MissingStateField fs)

(* Carried from the pinned source when it declares the field, kept when
   the rule stays, overridden by a set *)
let test_carry_over_and_stay () =
  no_errors
    (typecheck
       (header
      ^ {|
[P-09] When Capture(id) occurs, if status == Authorized, the system shall transition to Captured
       and set capture_id = id, auth_code = "override".
[P-10] When Touch occurs, if status == Captured, the system shall stay in Captured.
[P-11] When Void occurs, if status == Captured, the system shall stay and set capture_id = "x".
|}
       ))

let test_declarations () =
  let decl_error states =
    errors
      (typecheck
         (Printf.sprintf
            {|domain Payment {
  entity Payment { amount: Int }
  states { %s }
  initial Pending
  events { }
  commands { }
}
|}
            states))
  in
  let expect kind sub states =
    let fs = decl_error states in
    has_message sub (the kind fs)
  in
  expect DuplicateDeclaration "state A declares field x twice" "Pending, A { x: Int, x: Int }";
  expect DuplicateDeclaration "declared in entity Payment and in state A"
    "Pending, A { amount: Int }";
  expect TypeMismatch "field x is Bool in state B but Int in state A"
    "Pending, A { x: Int }, B { x: Bool }";
  expect TypeMismatch "a state's fields are Int, Bool, String, an enum or a named type"
    "Pending, A { xs: Set<Int> }";
  expect DuplicateDeclaration "implicit state field" "Pending, A { status: Int }"

(* --- Checks over the flat encoding --- *)

let lint src = (Lint.Z3_check.lint ~depth:4 (parse_string src)).findings

let test_lint_clean () =
  let fs = lint payment in
  no_errors fs;
  Alcotest.(check int)
    "no warnings but coverage gaps" 0
    (List.length (List.filter (fun f -> f.severity = Warning && f.kind <> CoverageGap) fs))

(* Counterexamples show a payload field only in its states *)
let test_witness_display () =
  let src =
    header ^ payment_rules
    ^ {|
[P-20] While in Refunded, Payment shall have refund_id == "never".
|}
  in
  let f = the InvariantViolation (errors (lint src)) in
  let path =
    match f.counterexample with Some p -> p | None -> Alcotest.fail "expected a counterexample"
  in
  let names (w : witness) = List.map fst w in
  Alcotest.(check (list string)) "initial" [ "status"; "amount" ] (names path.initial);
  Alcotest.(check (list (list string)))
    "after each step"
    [
      [ "status"; "amount"; "auth_code" ];
      [ "status"; "amount"; "auth_code"; "capture_id" ];
      [ "status"; "amount"; "refund_id" ];
    ]
    (List.map (fun (s : step) -> names s.state) path.steps)

(* Two states that differ only in a payload field their status lacks are
   equal *)
let test_equality () =
  let sym = Smt.Symbolic.create (parse_string payment) in
  let ctx = Smt.Symbolic.context sym in
  let a = Smt.Symbolic.fresh_state sym ~tag:"a" and b = Smt.Symbolic.fresh_state sym ~tag:"b" in
  let same_but name in_state =
    let solver = Z3.Solver.mk_simple_solver ctx in
    Z3.Solver.add solver
      [
        Smt.Symbolic.in_state sym a in_state;
        Z3.Boolean.mk_not ctx
          (Z3.Boolean.mk_eq ctx (Smt.Symbolic.field a name) (Smt.Symbolic.field b name));
        Smt.Symbolic.equal sym a b;
      ];
    Z3.Solver.check solver [] = Z3.Solver.SATISFIABLE
  in
  Alcotest.(check bool) "a stale auth_code in Pending" true (same_but "auth_code" "Pending");
  Alcotest.(check bool) "auth_code in Authorized" false (same_but "auth_code" "Authorized");
  Alcotest.(check bool) "amount anywhere" false (same_but "amount" "Pending")

(* --- Migrations --- *)

let replace ~sub ~by s = Str.global_replace (Str.regexp_string sub) by s

(* Version 2 settles a capture: [settled] exists only in Captured *)
let payment_v1 = replace ~sub:"domain Payment {" ~by:"domain Payment {\n  version 1" payment

let payment_v2 =
  payment
  |> replace ~sub:"domain Payment {" ~by:"domain Payment {\n  version 2"
  |> replace ~sub:"Captured { auth_code: String, capture_id: String }"
       ~by:"Captured { auth_code: String, capture_id: String, settled: Bool }"
  |> replace ~sub:"set capture_id = id" ~by:"set capture_id = id, settled = false"

let resolve_migration items =
  let source = "migration Payment from \"v1.orthos\" to \"v2.orthos\"\n" ^ items in
  match Ears.Parse.migration_of_string source with
  | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:"migration" e)
  | Ok m ->
      Ears.Migration_plan.resolve ~old_spec:(parse_string payment_v1)
        ~new_spec:(parse_string payment_v2) m

let test_migration () =
  no_errors (typecheck payment_v2);
  (* A new payload field is missing only where the target holds it *)
  let _, findings = resolve_migration "" in
  let f = the MigrationMissingField findings in
  Alcotest.(check (list string)) "the clause of Captured" [ "MIG-=Captured" ] f.rule_ids;
  has_message "is new" f;
  (* Set there, and the other payload fields are carried from the source state *)
  let plan, findings = resolve_migration "[M-1] Captured -> Captured and set settled = false.\n" in
  no_errors findings;
  let clause id = List.find (fun (c : Ears.Migration_plan.clause) -> c.id = id) plan.clauses in
  let field_names id = List.map fst (clause id).fields in
  Alcotest.(check (list string))
    "Captured's fields"
    [ "amount"; "auth_code"; "capture_id"; "settled" ]
    (field_names "M-1");
  Alcotest.(check (list string)) "Pending's fields" [ "amount" ] (field_names "MIG-=Pending");
  Alcotest.(check bool)
    "auth_code carried" true
    (List.assoc "auth_code" (clause "M-1").fields = Ears.Migration_plan.Carried);
  (* Entering a state from one that lacks its payload *)
  let _, findings =
    resolve_migration
      "[M-1] Captured -> Captured and set settled = false.\n\
       [M-2] Pending -> Captured and set settled = false.\n"
  in
  List.iter
    (has_message "has no value in the source state")
    (of_kind MigrationMissingField findings);
  Alcotest.(check int)
    "auth_code and capture_id" 2
    (List.length (of_kind MigrationMissingField findings));
  (* A set, or a guard read, outside the field's states *)
  let _, findings =
    resolve_migration
      "[M-1] Captured -> Captured and set settled = false.\n\
       [M-2] Pending -> Pending and set settled = true.\n"
  in
  has_message "exists only in Captured" (the FieldOutOfState findings);
  let _, findings =
    resolve_migration
      "[M-1] Captured -> Captured and set settled = false.\n\
       [M-2] Pending where auth_code == \"\" -> Pending.\n"
  in
  ignore (the FieldOutOfState findings)

(* --- Trace replay --- *)

let itf states =
  Printf.sprintf {|{ "vars": ["current", "lastEmitted"], "states": [ %s ] }|}
    (String.concat ", "
       (List.mapi
          (fun i (current, emitted) ->
            Printf.sprintf
              {|{ "#meta": { "index": %d }, "current": { %s }, "lastEmitted": { "#set": [ %s ] } }|}
              i current
              (String.concat ", " (List.map (Printf.sprintf {|{ "tag": %S }|}) emitted)))
          states))

let replay states =
  Traces.Trace.verify_trace (Ears.Elaborate.spec (parse_string payment)) (itf states)

let test_trace_replay () =
  let pending = {|"status": { "tag": "Pending" }, "amount": { "#bigint": "5" }|} in
  let authorized =
    {|"status": { "tag": "Authorized" }, "amount": { "#bigint": "5" }, "auth_code": "a"|}
  in
  let captured code =
    Printf.sprintf
      {|"status": { "tag": "Captured" }, "amount": { "#bigint": "5" }, "auth_code": %S, "capture_id": "c"|}
      code
  in
  let ok what states =
    match replay states with
    | Ok _ -> ()
    | Error vs ->
        Alcotest.failf "%s: %s" what
          (String.concat "; " (List.map Traces.Trace.string_of_violation vs))
  in
  (* Payload fields only in their states *)
  ok "a run" [ (pending, []); (authorized, []); (captured "a", [ "Charge" ]) ];
  (* The stale fields of a flat record are not part of the state *)
  ok "stale fields"
    [
      (pending ^ {|, "auth_code": "", "capture_id": "", "refund_id": ""|}, []);
      (authorized ^ {|, "capture_id": "", "refund_id": ""|}, []);
    ];
  (* Leaving Authorized for Pending drops the code *)
  ok "a dropped payload" [ (pending, []); (authorized, []); (pending, []) ];
  (* Capture carries the code: a changed one is no rule's step *)
  (match replay [ (pending, []); (authorized, []); (captured "b", [ "Charge" ]) ] with
  | Ok _ -> Alcotest.fail "a changed carried field must be illegal"
  | Error vs ->
      if not (List.exists (function Traces.Trace.IllegalTransition _ -> true | _ -> false) vs)
      then
        Alcotest.failf "expected an illegal transition, got: %s"
          (String.concat "; " (List.map Traces.Trace.string_of_violation vs)));
  (* A state without its payload is not a state of the spec *)
  match
    replay
      [ (pending, []); ({|"status": { "tag": "Authorized" }, "amount": { "#bigint": "5" }|}, []) ]
  with
  | Ok _ -> Alcotest.fail "Authorized without auth_code must be refused"
  | Error _ -> ()

(* --- Diff --- *)

(* A payload field is declared with its states, and a witness shows it
   only in them *)
let test_diff () =
  let old_spec = parse_string payment_v1 and new_spec = parse_string payment_v2 in
  let t = Diff.compare ~depth:2 ~proof_timeout_ms:0 ~proof_budget_ms:0 old_spec new_spec in
  let fields =
    List.filter_map
      (fun (c : Diff.interface_change) ->
        match (c.item, c.delta) with
        | Field, Added text -> Some text
        | Field, (Removed _ | Changed _) -> Alcotest.failf "unexpected change of %s" c.name
        | ( ( Domain | Entity | State | Event | Command | Enum | Terminal | Import | Const | Config
            | Definition | Type | Function ),
            _ ) ->
            None)
      t.interface
  in
  Alcotest.(check (list string)) "added" [ "settled: Bool (in Captured)" ] fields;
  let moved =
    replace ~sub:"Refunded { refund_id: String }"
      ~by:"Refunded { refund_id: String, auth_code: String }" payment_v2
    |> replace ~sub:"set refund_id = id" ~by:"set refund_id = id, auth_code = auth_code"
  in
  no_errors (typecheck moved);
  let t =
    Diff.compare ~depth:2 ~proof_timeout_ms:0 ~proof_budget_ms:0 new_spec (parse_string moved)
  in
  match
    List.find_map
      (fun (c : Diff.interface_change) ->
        match c.delta with
        | Changed { before; after } when c.name = "auth_code" -> Some (before, after)
        | Added _ | Removed _ | Changed _ -> None)
      t.interface
  with
  | Some (before, after) ->
      Alcotest.(check string) "before" "auth_code: String (in Authorized, Captured)" before;
      Alcotest.(check string) "after" "auth_code: String (in Authorized, Captured, Refunded)" after
  | None -> Alcotest.fail "expected auth_code to change scope"

let test_state_group_payloads () =
  (* F-20: auth_code exists in both Authorized and Captured, so a rule whose
     guard admits only those two states may read, carry, and update it on stay *)
  let src =
    header
    ^ {|
[P-01] Every Payment shall have amount > 0.
[P-02] When Authorize(code) occurs, if status == Pending and code != "",
       the system shall transition to Authorized and set auth_code = code.
[P-03] When Capture(id) occurs, if status != Pending and status != Refunded and id != "" and auth_code != "",
       the system shall transition to Captured and set capture_id = id
       and emit Charge(auth_code).
[P-04] When Touch occurs, if (status == Authorized or status == Captured) and auth_code != "",
       the system shall stay and set auth_code = "touched"
       and emit Charge(auth_code).
[P-05] When Refund(id) occurs, if status == Captured and id != "",
       the system shall transition to Refunded and set refund_id = id
       and emit Audit(capture_id).
[P-06] When Void occurs, if status == Authorized,
       the system shall transition to Pending.
|}
  in
  let spec = parse_string src in
  no_errors (typecheck src);
  let r = Lint.Z3_check.lint spec in
  no_errors r.findings;
  (* Codegen + Z3 translation validation across TS, Rust, OCaml *)
  let model = Model.Ir.of_spec spec in
  let ts = Codegen.Ts.generate model in
  let rs = Codegen.Rust.generate model in
  let ml = Codegen.Ocaml.generate model in
  List.iter
    (fun (name, res) ->
      match res with
      | Ok _ -> ()
      | Error f ->
          Alcotest.failf "%s validation failed: %s" name (Validate.Equiv.string_of_failure f))
    [
      ("ts", Validate.Equiv.validate_ts spec ts);
      ("rust", Validate.Equiv.validate_rust spec rs);
      ("ocaml", Validate.Equiv.validate_ocaml spec ml);
    ];
  (* A state group that includes a state lacking auth_code (Pending) is still rejected *)
  let bad =
    rules_error FieldOutOfState
      {|[P-09] When Touch occurs, if status == Authorized or status == Pending,
       the system shall stay and set auth_code = "x".|}
  in
  has_message "sets field auth_code, which exists only in Authorized, Captured" bad

let () =
  Alcotest.run "orthos payloads"
    [
      ( "language",
        [
          Alcotest.test_case "parse" `Quick test_parse;
          Alcotest.test_case "hash" `Quick test_hash_unchanged;
          Alcotest.test_case "read out of state" `Quick test_read_out_of_state;
          Alcotest.test_case "write out of state" `Quick test_write_out_of_state;
          Alcotest.test_case "missing field" `Quick test_missing_field;
          Alcotest.test_case "carry-over and stay" `Quick test_carry_over_and_stay;
          Alcotest.test_case "state-group payload reads and updates (F-20)" `Quick
            test_state_group_payloads;
          Alcotest.test_case "declarations" `Quick test_declarations;
        ] );
      ( "checks",
        [
          Alcotest.test_case "lint" `Quick test_lint_clean;
          Alcotest.test_case "witnesses" `Quick test_witness_display;
          Alcotest.test_case "equality" `Quick test_equality;
          Alcotest.test_case "migration" `Quick test_migration;
          Alcotest.test_case "trace replay" `Quick test_trace_replay;
          Alcotest.test_case "diff" `Quick test_diff;
        ] );
    ]
