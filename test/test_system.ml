(* System files: parsing, the shape conditions S1 to S6, and invariants
   proved for any number of members on the generic product, or violated
   with a path that has one member *)

open Ears.Finding
open System_fixtures

(* --- Parsing --- *)

(* Caps parse to the aggregate encoding and read back as written *)
let test_parse_caps () =
  let text =
    header ^ rules
    ^ {|
[S-93] The system shall have count(i in items where i.seen > 0) <= 2.
[S-94] Every g in groups shall have count(i in items on g where i.closed) < 2.
[S-95] Every g in groups shall have sum(i in items on g, i.seen) <= 9.
|}
  in
  match Ears.Parse.system_of_string text with
  | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:"shop.system" e)
  | Ok sys ->
      Alcotest.(check (list string))
        "read back"
        [
          "count(i in items where i.seen > 0) <= 2";
          "count(i in items on g where i.closed) < 2";
          "sum(i in items on g, i.seen) <= 9";
        ]
        (List.map
           (fun (i : Ears.System_ast.invariant) -> Ears.System_ast.string_of_expr i.predicate)
           sys.invariants);
      Alcotest.(check bool)
        "the system as a whole" true
        ((List.hd sys.invariants).head = Ears.System_ast.Whole)

let test_parse () =
  match Ears.Parse.system_of_string (header ^ rules ^ invariants) with
  | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:"shop.system" e)
  | Ok sys -> (
      Alcotest.(check int) "components" 3 (List.length sys.components);
      Alcotest.(check int) "rules" 6 (List.length sys.rules);
      Alcotest.(check int) "invariants" 2 (List.length sys.invariants);
      let i = List.hd sys.invariants in
      Alcotest.(check string)
        "a member's field reads back as written" "i.closed == (hub.status == Hub::Closed)"
        (Ears.System_ast.string_of_expr i.predicate);
      match (List.nth sys.rules 1).outcome with
      | Effects
          [
            Create
              {
                pop = "items";
                on = Some (Var "g");
                then_step = Some { call_event = "Join"; _ };
                values;
                _;
              };
          ] ->
          Alcotest.(check (list string)) "values" [ "closed" ] (List.map fst values)
      | _ -> Alcotest.fail "S-20 creates items[id] on g and steps it with Join")

(* A dot followed by a name is a field; one followed by a space ends the
   rule *)
let test_parse_errors () =
  let bad =
    header
    ^ "\n[S-1] When Close occurs, the system shall step hub with Close and step it with Raise.\n"
  in
  match Ears.Parse.system_of_string bad with
  | Ok _ -> Alcotest.fail "`step it` without a create parses"
  | Error e -> Alcotest.(check bool) "message" true (Test_util.contains "step it" e.message)

(* --- Proofs --- *)

let test_proof () =
  let findings, r =
    lint
      (shop
         ~invariants:
           "\n[S-90] Every i in items shall have i.closed == (hub.status == Hub::Closed).\n"
         ())
  in
  expect_clean findings;
  Alcotest.(check bool) "S-90 proved" true (is_proved (level_of "S-90" r));
  Alcotest.(check bool) "the parent link proved" true (is_proved (level_of "items.group" r));
  Alcotest.(check (list string)) "no finding" [] (List.map format_finding r.findings)

let test_violation_has_one_member () =
  let findings, r =
    lint (shop ~invariants:"\n[S-92] Every i in items shall have i.seen < hub.level.\n" ())
  in
  expect_clean findings;
  let f = violation "S-92" r in
  Alcotest.(check (list string))
    "path"
    [ "MakeGroup -> S-10"; "AddItem -> S-20 (items:I-10)" ]
    (path_of f);
  Alcotest.(check bool) "one member" true (Test_util.contains "1 member of items" f.message);
  (* The path names the member by its key *)
  let last = List.nth (Option.get f.counterexample).steps 1 in
  Alcotest.(check bool)
    "keyed fields" true
    (List.exists
       (fun (name, _) -> Test_util.contains "items[" name && Test_util.contains "].seen" name)
       last.state)

(* A broadcast that misses the members: the replica drifts *)
let test_torn_broadcast () =
  let rules =
    Test_util.(
      let i = index_of "[S-31]" rules in
      String.sub rules 0 i
      ^ "[S-31] When Reopen occurs,\n       the system shall step hub with Reopen.\n"
      ^ String.sub rules (index_of "[S-40]" rules) (String.length rules - index_of "[S-40]" rules))
  in
  let findings, r =
    lint
      (shop ~rules
         ~invariants:
           "\n[S-90] Every i in items shall have i.closed == (hub.status == Hub::Closed).\n"
         ())
  in
  expect_clean findings;
  let f = violation "S-90" r in
  Alcotest.(check bool)
    "the path reopens the hub without the items, or an item on its own" true
    (List.exists
       (fun s -> Test_util.contains "Reopen -> S-31" s || Test_util.contains ".HubOpened ->" s)
       (path_of f))

(* An item that retires on its own and, unless [handles], has no rule for
   the Seen that S-40 broadcasts to every item of a group *)
let retiring_item ~handles =
  let text = item () in
  let replace a b t =
    Test_util.(
      String.sub t 0 (index_of a t)
      ^ b
      ^ String.sub t
          (index_of a t + String.length a)
          (String.length t - index_of a t - String.length a))
  in
  text
  |> replace "states { New, Live }" "states { New, Live, Retired }"
  |> replace "HubOpened }" "HubOpened, Retire }"
  |> fun t ->
  t ^ "[I-14] When Retire occurs, if status == Live, the system shall transition to Retired.\n"
  ^
  if handles then
    "[I-15] When Seen(l) occurs, if status == Retired, the system shall ignore because \"retired \
     items keep their last level\".\n"
  else ""

let broadcast_gaps (r : System.Lint.result) =
  List.filter (fun f -> f.kind = BroadcastUnhandled) r.findings

(* Items are stepped with Seen only while Live; New has no rule either, but
   an item leaves New in the step that creates it, so only a reachable
   state is reported, with the path to it *)
let test_broadcast_unhandled () =
  let findings, clean = lint (shop ()) in
  expect_clean findings;
  Alcotest.(check string) "the shop's New is unreachable" "" (show (broadcast_gaps clean));
  let findings, r = lint (shop ~item:(retiring_item ~handles:false) ()) in
  expect_clean findings;
  (match broadcast_gaps r with
  | [ f ] ->
      Alcotest.(check (list string)) "the broadcasting rule" [ "S-40" ] f.rule_ids;
      Alcotest.(check bool) "an error" true (f.severity = Error);
      Alcotest.(check bool) "names the state" true (Test_util.contains "reach Retired" f.message);
      Alcotest.(check bool)
        "the path retires the item" true
        (List.exists (fun s -> Test_util.contains "Retire -> items:I-14" s) (path_of f))
  | fs -> Alcotest.failf "expected one broadcast-unhandled finding, got:\n%s" (show fs));
  Alcotest.(check bool)
    "a coverage check is not evidence" false
    (List.exists (fun (e : evidence) -> subject_name e.subject = "S-40") r.evidence);
  let _, fixed = lint (shop ~item:(retiring_item ~handles:true) ()) in
  Alcotest.(check string) "an ignore handles it" "" (show (broadcast_gaps fixed))

(* The member's [create] checks its initial state: an item that must start
   open cannot be created closed, so S-21 is rejected once the hub is
   closed; the path closes it first *)
let test_create_not_initial () =
  let findings, r =
    lint (shop ~item:(item ~initial:{|group == "" and seen == 0 and not closed|} ()) ())
  in
  expect_clean findings;
  match List.filter (fun f -> f.kind = CreateNotInitial) r.findings with
  | [ f ] ->
      Alcotest.(check (list string)) "the creating rule" [ "S-21" ] f.rule_ids;
      Alcotest.(check bool) "an error" true (f.severity = Error);
      let path = path_of f in
      Alcotest.(check bool)
        "the hub closes first" true
        (List.exists (fun s -> Test_util.contains "Close -> S-30" s) path);
      Alcotest.(check bool)
        "the step is the refused creation" true
        (Test_util.contains "create items refused" (List.nth path (List.length path - 1)))
  | fs -> Alcotest.failf "expected one create-not-initial finding, got:\n%s" (show fs)

(* A member's range types hold in the product: a group sets its size from
   its own event's param, so the size is never negative only because the
   param is a Size; the same param as a plain Int breaks it *)
let sized_group range =
  Printf.sprintf
    {|
domain Group {
  type Size = Int%s
  entity Group { size: Size }
  states { Active, Frozen { frozen_level: Int } }
  initial Active where size == 0
  events { Freeze(l: Int), Thaw, Grow, Resize(n: Size) }
  commands { }
}

[G-10] When Freeze(l) occurs, if status == Active, the system shall transition to Frozen and set frozen_level = l.
[G-11] When Freeze(l) occurs, if status == Frozen, the system shall reject with "already frozen".
[G-12] When Thaw occurs, if status == Frozen, the system shall transition to Active.
[G-13] When Grow occurs, the system shall stay and set size = size + 1.
[G-14] When Resize(n) occurs, the system shall stay and set size = n.
|}
    range

let test_member_ranges () =
  let shop_with range =
    let dir =
      directory
        [
          ("hub.orthos", hub);
          ("group.orthos", sized_group range);
          ("item.orthos", item ());
          ("shop.system", header ^ rules ^ "\n[S-93] Every g in groups shall have g.size >= 0.\n");
        ]
    in
    Filename.concat dir "shop.system"
  in
  let findings, r = lint (shop_with " in 0..") in
  expect_clean findings;
  Alcotest.(check bool) "S-93 proved" true (is_proved (level_of "S-93" r));
  let findings, r = lint (shop_with "") in
  expect_clean findings;
  ignore (violation "S-93" r)

(* --- The shape conditions --- *)

let rule text = rules ^ text

(* S1: a rule or an invariant reads only the instances it may *)
let test_s1 () =
  expect_clean
    (check_findings
       (shop ~invariants:"\n[S-93] Every i in items shall have groups[i.group].size >= 0.\n" ()));
  expect_shape ~condition:"S1"
    (check_findings
       (shop ~invariants:"\n[S-93] Every i in items shall have groups[\"main\"].size >= 0.\n" ()));
  expect_shape ~condition:"S1"
    (check_findings
       (shop
          ~rules:
            (rule
               "\n\
                [S-50] When MakeGroup(g) occurs, if groups[\"x\"].size > 0, the system shall \
                reject with \"no\".\n")
          ()))

(* A rule may step a member together with its parent or a singleton (a
   counter kept with its children; S2 before SYS-01 step 7): the proofs
   follow the member's anonymous siblings, and stay proofs for any number
   of members *)
let test_shared_state () =
  expect_clean
    (check_findings
       (shop
          ~rules:
            (Test_util.(
               let i = index_of "[S-21]" rules in
               String.sub rules 0 i)
            ^ "[S-22] When AddItem(id, g) occurs, if g in groups, the system shall create \
               items[id] on g and step it with Join(g) and step groups[g] with Grow.\n")
          ~invariants:"" ()));
  let raised =
    shop
      ~rules:
        (rule
           "\n\
            [S-60] When Freeze(g) occurs, if g in groups, the system shall step groups[g] with \
            Grow and step hub with Raise.\n")
      ()
  in
  let findings, r = lint raised in
  expect_clean findings;
  List.iter
    (fun id ->
      if not (is_proved (level_of id r)) then
        Alcotest.failf "%s not proved:\n%s" id (show r.findings))
    [ "S-90"; "S-91" ]

(* S3: [all] only as a conjunct of a guard that changes state, [any] only
   where nothing changes *)
let test_s3 () =
  expect_clean
    (check_findings
       (shop
          ~rules:
            (rule
               "\n\
                [S-32] When Close occurs, if any i in items (i.seen > 3), the system shall reject \
                with \"busy\".\n")
          ()));
  expect_clean
    (check_findings
       (shop
          ~rules:
            {|
[S-10] When MakeGroup(g) occurs, the system shall create groups[g].
[S-30] When Close occurs, if all i in items (i.seen <= 3), the system shall step hub with Close and step every i in items with HubClosed.
|}
          ~invariants:"" ()));
  expect_shape ~condition:"S3"
    (check_findings
       (shop
          ~rules:
            {|
[S-10] When MakeGroup(g) occurs, the system shall create groups[g].
[S-30] When Close occurs, if any i in items (i.seen > 3), the system shall step hub with Close and step every i in items with HubClosed.
|}
          ~invariants:"" ()));
  expect_shape ~condition:"S3"
    (check_findings
       (shop
          ~rules:
            {|
[S-10] When MakeGroup(g) occurs, the system shall create groups[g].
[S-30] When Close occurs, if hub.level > 0 or all i in items (i.seen <= 3), the system shall step hub with Close and step every i in items with HubClosed.
|}
          ~invariants:"" ()));
  expect_shape ~condition:"S3"
    (check_findings
       (shop ~invariants:"\n[S-94] Every i in items shall have all j in items (j.seen == i.seen).\n"
          ()))

(* S4: a parent link is set when a member is created, and never again *)
let test_s4 () =
  expect_clean (check_findings (shop ()));
  expect_shape ~condition:"S4"
    (check_findings
       (shop ~item:(item ~join:"the system shall transition to Live and set group = g" ()) ()));
  expect_shape ~condition:"S4"
    (check_findings
       (shop
          ~rules:
            {|
[S-10] When MakeGroup(g) occurs, the system shall create groups[g].
[S-20] When AddItem(id, g) occurs, if g in groups, the system shall create items[id] and step it with Join(g).
|}
          ~invariants:"" ()))

(* S5: a rule addressed to one instance steps it and its own children *)
let test_s5 () =
  expect_clean (check_findings (shop ()));
  expect_shape ~condition:"S5"
    (check_findings
       (shop
          ~rules:
            {|
[S-10] When MakeGroup(g) occurs, the system shall create groups[g].
[S-40] When Freeze(g) occurs,
       if g in groups,
       the system shall step groups[g] with Freeze(hub.level)
       and step every i in items with Seen(hub.level).
|}
          ~invariants:"" ()));
  (* The rules of one event address the same instances *)
  expect_shape ~condition:"S5"
    (check_findings
       (shop
          ~rules:
            {|
[S-10] When MakeGroup(g) occurs, the system shall create groups[g].
[S-40] When Freeze(g) occurs, if hub.level > 3, the system shall step hub with Raise.
[S-41] When Freeze(g) occurs, if g in groups, the system shall step groups[g] with Freeze(hub.level).
|}
          ~invariants:"" ()))

(* S6: one step per component in a system step *)
let test_s6 () =
  expect_clean (check_findings (shop ()));
  expect_shape ~condition:"S6"
    (check_findings
       (shop
          ~rules:
            (rule
               "\n\
                [S-70] When Reopen occurs, the system shall step hub with Raise and step hub with \
                Raise.\n")
          ()))

(* A state-scoped field of another component is read where its state is
   pinned *)
let test_pinned_across_components () =
  expect_clean
    (check_findings
       (shop
          ~invariants:
            "\n\
             [S-95] Every i in items shall have groups[i.group].status != Group::Frozen or \
             groups[i.group].frozen_level >= 0.\n"
          ()));
  let fs =
    check_findings
      (shop ~invariants:"\n[S-95] Every i in items shall have groups[i.group].frozen_level >= 0.\n"
         ())
  in
  Alcotest.(check bool)
    "field-out-of-state" true
    (List.exists (fun f -> f.kind = FieldOutOfState) fs)

let test_type_errors () =
  let fs =
    check_findings
      (shop ~invariants:"\n[S-96] Every i in items shall have i.seen == hub.status.\n" ())
  in
  Alcotest.(check bool) "type-mismatch" true (List.exists (fun f -> f.kind = TypeMismatch) fs);
  let fs =
    check_findings (shop ~invariants:"\n[S-96] Every i in items shall have i.nothing == 1.\n" ())
  in
  Alcotest.(check bool) "unknown-name" true (List.exists (fun f -> f.kind = UnknownName) fs)

(* The example of the language reference, over the members above *)
let test_reference_example () =
  let text = read "../docs/site/src/reference/spec-language.md" in
  let from = Test_util.index_of "## System files" text in
  let start =
    Test_util.index_of "```text\n" (String.sub text from (String.length text - from)) + from + 8
  in
  let stop =
    Test_util.index_of "```" (String.sub text start (String.length text - start)) + start
  in
  let dir =
    directory
      [
        ("hub.orthos", hub);
        ("group.orthos", group);
        ("item.orthos", item ());
        ("shop.system", String.sub text start (stop - start));
      ]
  in
  let findings, r = lint (Filename.concat dir "shop.system") in
  Alcotest.(check (list string)) "no findings" [] (List.map format_finding (findings @ r.findings));
  List.iter
    (fun id -> Alcotest.(check bool) (id ^ " proved") true (is_proved (level_of id r)))
    [ "S-90"; "S-91"; "items.group" ]

(* A member's pure function: a member rule's call is a value its contract
   constrains, so S-91 holds as long as [cap] never exceeds its argument *)
let test_member_fns () =
  let capped ensures =
    let text = item () in
    let with_fn =
      Str.replace_first
        (Str.regexp_string "  commands { }\n")
        (Printf.sprintf "  commands { }\n  pure fn cap(l: Int) -> Int ensures %s\n" ensures)
        text
    in
    Str.replace_first (Str.regexp_string "set seen = l.") "set seen = cap(l)." with_fn
  in
  let findings, r = lint (shop ~item:(capped "result <= l") ()) in
  expect_clean (findings @ r.findings);
  Alcotest.(check bool) "S-91 proved" true (is_proved (level_of "S-91" r));
  let _, r = lint (shop ~item:(capped "result >= 0") ()) in
  ignore (violation "S-91" r)

(* --- The command --- *)

(* The system checker resolves every method call, so an unresolved one reaching the emitters is an
   internal error: neither may print it as a guard that always holds. *)
let test_unresolved_call_raises () =
  let loaded =
    match (System.Load.load (shop ())).loaded with
    | Some l -> l
    | None -> Alcotest.fail "the shop does not load"
  in
  let unresolved = Ears.Ast.Call (".nowhere", [ Ears.Ast.Var "hub" ]) in
  let system =
    {
      loaded.system with
      rules =
        List.map
          (fun (r : Ears.System_ast.rule) -> { r with guard = Some unresolved })
          loaded.system.rules;
    }
  in
  let broken = { loaded with system } in
  let raises name generate =
    match generate broken with
    | (_ : string) -> Alcotest.failf "%s printed an unresolved call" name
    | exception Invalid_argument _ -> ()
  in
  raises "rust" Codegen.System_rust.generate;
  raises "typescript" (fun l -> Codegen.System_ts.generate l)

(* System steps divide as the proofs do: Euclidean, through the same helpers as the member cores
   (JavaScript's and Rust's [%] truncate toward zero), and they define the helpers they call *)
let test_euclidean_division () =
  let loaded =
    match (System.Load.load "../examples/refunds/refunds.system").loaded with
    | Some l -> l
    | None -> Alcotest.fail "the refunds system does not load"
  in
  let open Ears.Ast in
  let odd = BinOp (Eq, BinOp (Mod, Var "amount", IntLit 3), IntLit 2) in
  let system =
    {
      loaded.system with
      rules =
        List.map
          (fun (r : Ears.System_ast.rule) ->
            if r.id = "PS-20" then { r with guard = Some odd } else r)
          loaded.system.rules;
    }
  in
  let divides = { loaded with system } in
  let ts = Codegen.System_ts.generate divides and rust = Codegen.System_rust.generate divides in
  List.iter
    (fun (target, code, call, helper) ->
      Alcotest.(check bool) (target ^ " calls " ^ call) true (Test_util.contains call code);
      Alcotest.(check bool) (target ^ " defines " ^ helper) true (Test_util.contains helper code);
      Alcotest.(check bool) (target ^ " never truncates") false (Test_util.contains "% 3" code))
    [
      ("typescript", ts, "intMod(event.amount, 3n)", "function intMod(");
      ("rust", rust, "int_mod(amount, 3)", "fn int_mod(");
    ]

let test_cli () =
  let code, _, err = Test_util.run [ "lint"; Filename.concat refunds_dir "refunds.system" ] in
  Alcotest.(check int) "exit" 0 code;
  Alcotest.(check bool)
    "summary" true
    (Test_util.contains "proved for any number of payments and refunds" err);
  let code, out, _ =
    Test_util.run [ "lint"; "--format"; "json"; Filename.concat refunds_dir "refunds.system" ]
  in
  Alcotest.(check int) "json exit" 0 code;
  let json = Yojson.Safe.from_string out in
  Alcotest.(check bool) "evidence" true (Yojson.Safe.Util.member "evidence" json <> `Null);
  let code, out, _ =
    Test_util.run [ "gen"; Filename.concat refunds_dir "refunds.system"; "--target"; "ts" ]
  in
  Alcotest.(check int) "gen exit" 0 code;
  Alcotest.(check bool) "emits system step" true (Test_util.contains "export function step(" out);
  Alcotest.(check bool) "no double-underscore locals" false (Test_util.contains "__" out);
  Alcotest.(check bool) "no as any casts" false (Test_util.contains "as any" out);
  Alcotest.(check bool)
    "per-event handler" true
    (Test_util.contains "function handleIssueRefund(" out);
  Alcotest.(check bool) "typed commands" true (Test_util.contains "Payment.PaymentCommand" out);
  let code, out, _ =
    Test_util.run [ "gen"; Filename.concat refunds_dir "refunds.system"; "--target"; "rust" ]
  in
  Alcotest.(check int) "gen rust exit" 0 code;
  Alcotest.(check bool) "emits rust system step" true (Test_util.contains "pub fn step(" out);
  Alcotest.(check bool)
    "rust per-event handler" true
    (Test_util.contains "fn handle_issue_refund(" out);
  Alcotest.(check bool)
    "rust typed commands" true
    (Test_util.contains "payment::PaymentCommand" out);
  Alcotest.(check bool) "no double-underscore locals in rust" false (Test_util.contains "__" out)

let () =
  Alcotest.run "system"
    [
      ( "parse",
        [
          Alcotest.test_case "a system file" `Quick test_parse;
          Alcotest.test_case "caps" `Quick test_parse_caps;
          Alcotest.test_case "errors" `Quick test_parse_errors;
        ] );
      ( "shape",
        [
          Alcotest.test_case "S1 locality" `Quick test_s1;
          Alcotest.test_case "shared state" `Quick test_shared_state;
          Alcotest.test_case "S3 conjunctive coordination" `Quick test_s3;
          Alcotest.test_case "S4 fixed parents" `Quick test_s4;
          Alcotest.test_case "S5 scoped broadcasts" `Quick test_s5;
          Alcotest.test_case "S6 atomicity" `Quick test_s6;
          Alcotest.test_case "state-scoped fields across components" `Quick
            test_pinned_across_components;
          Alcotest.test_case "types" `Quick test_type_errors;
        ] );
      ( "proofs",
        [
          Alcotest.test_case "proved for any number of members" `Quick test_proof;
          Alcotest.test_case "violated with one member" `Quick test_violation_has_one_member;
          Alcotest.test_case "torn broadcast" `Quick test_torn_broadcast;
          Alcotest.test_case "a broadcast a reachable state does not handle" `Quick
            test_broadcast_unhandled;
          Alcotest.test_case "a creation the member's initial state refuses" `Quick
            test_create_not_initial;
          Alcotest.test_case "a member's range types" `Quick test_member_ranges;
          Alcotest.test_case "a member's pure functions" `Quick test_member_fns;
        ] );
      ( "cli",
        [
          Alcotest.test_case "lint and gen" `Quick test_cli;
          Alcotest.test_case "the reference example" `Quick test_reference_example;
          Alcotest.test_case "an unresolved method call raises" `Quick test_unresolved_call_raises;
          Alcotest.test_case "Euclidean division in system steps" `Quick test_euclidean_division;
        ] );
    ]
