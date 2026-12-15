(* FIND-07: field roles. [money] and the bounds are invariants named after the field and the role;
   a [counter] never decreases. *)

let parse_string s =
  match Ears.Parse.spec_of_string s with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

let capture
    ?(fields = "captured: Int money, refunded: Int money at most captured, attempts: Int counter")
    ?(refund_guard = "and refunded + amount <= captured") ?(reset = "attempts") () =
  Printf.sprintf
    {|
domain Capture {
  entity Capture { %s }
  states { Open, Closed }
  initial Open where captured == 100 and refunded == 0 and attempts == 0
  terminal Closed
  events { Refund(amount: Int), Retry, Reset, Close }
  commands { PersistState persists }
}

[C-01] When Refund(amount) occurs, if status == Open and amount > 0 %s,
       the system shall stay and set refunded = refunded + amount and emit PersistState.
[C-02] When Refund(amount) occurs, if status == Open and not (amount > 0 %s),
       the system shall reject with "bad amount".
[C-03] When Retry occurs, if status == Open,
       the system shall stay and set attempts = attempts + 1.
[C-04] When Reset occurs, if status == Open,
       the system shall stay and set attempts = %s.
[C-05] When Close occurs, if status == Open,
       the system shall transition to Closed and emit PersistState.
|}
    fields refund_guard refund_guard reset

let ids_of kind fs =
  List.concat_map (fun (f : Ears.Finding.finding) -> if f.kind = kind then f.rule_ids else []) fs

let test_roles_are_rules () =
  let spec = parse_string (capture ()) in
  let roles = List.map Ears.Ast.field_role_id spec.field_roles in
  Alcotest.(check (list string))
    "roles in order"
    [ "captured:money"; "refunded:money"; "refunded:at-most:captured"; "attempts:counter" ]
    roles;
  let rule_ids = List.map (fun (r : Ears.Ast.rule) -> r.id) spec.rules in
  Alcotest.(check (list string))
    "money and the bound are invariants, before the spec's rules"
    [ "captured:money"; "refunded:money"; "refunded:at-most:captured" ]
    (List.filteri (fun i _ -> i < 3) rule_ids);
  Alcotest.(check bool) "a counter is no invariant" false (List.mem "attempts:counter" rule_ids);
  List.iter
    (fun (r : Ears.Ast.rule) ->
      if String.contains r.id ':' then Alcotest.(check int) (r.id ^ " on the entity line") 3 r.line)
    spec.rules

let test_consistent_spec_proved () =
  let res = Lint.Z3_check.lint (parse_string (capture ())) in
  Alcotest.(check int) "no errors" 0 (List.length (Ears.Finding.errors res.findings));
  Alcotest.(check (list string))
    "no role reported redundant" []
    (ids_of RedundantInvariant res.findings);
  let level id =
    match res.evidence with
    | Some ev ->
        List.find_map
          (fun (e : Ears.Finding.evidence) -> if e.subject = Rule id then Some e.level else None)
          ev
    | None -> None
  in
  List.iter
    (fun id ->
      match level id with
      | Some (Proved _) -> ()
      | Some _ | None -> Alcotest.failf "%s is proved" id)
    [ "refunded:at-most:captured"; "attempts:counter" ]

let test_bound_violated () =
  let fs = Lint.Z3_check.check_spec (parse_string (capture ~refund_guard:"" ())) in
  Alcotest.(check bool)
    "refunding more than captured breaks the bound" true
    (List.mem "refunded:at-most:captured" (ids_of InvariantViolation fs))

let test_counter_decreases () =
  let fs = Lint.Z3_check.check_spec (parse_string (capture ~reset:"0" ())) in
  match List.find_opt (fun (f : Ears.Finding.finding) -> f.kind = CounterDecreases) fs with
  | Some f ->
      Alcotest.(check (list string))
        "names the role and the rule" [ "attempts:counter"; "C-04" ] f.rule_ids;
      Alcotest.(check (option int)) "at the field" (Some 3) f.line;
      let path = Option.get f.counterexample in
      Alcotest.(check (list string))
        "a retry, then the reset that lowers it" [ "Retry"; "Reset" ]
        (List.map (fun (s : Ears.Finding.step) -> s.event) path.steps)
  | None -> Alcotest.fail "a reset to 0 lowers the counter"

let test_bad_roles () =
  let fs =
    Ears.Typecheck.check
      (parse_string
         (capture ~fields:"captured: Int, refunded: Int, attempts: Int, flag: Bool counter" ()))
  in
  Alcotest.(check (list string)) "a counter is an Int" [ "flag:counter" ] (ids_of TypeMismatch fs);
  match
    Ears.Parse.spec_of_string
      (capture ~fields:"captured: Int money, refunded: Int frozen, attempts: Int" ())
  with
  | Ok _ -> Alcotest.fail "an unknown role is a syntax error"
  | Error e ->
      Alcotest.(check bool)
        "names the roles" true
        (Test_util.contains_substring ~sub:"expected a field role"
           (Ears.Parse.string_of_error ~file:"f" e))

let test_questions_decided () =
  let r = Lint.Questions.ask ~depth:4 (parse_string (capture ())) in
  let asked key = List.exists (fun (q : Lint.Questions.question) -> q.key = key) r.questions in
  Alcotest.(check bool) "a counter's decrease is not asked" false (asked "decrease:attempts");
  Alcotest.(check bool) "nor its increase" false (asked "increase:attempts")

let test_hash () =
  let without = parse_string (capture ~fields:"captured: Int, refunded: Int, attempts: Int" ()) in
  let counted =
    parse_string (capture ~fields:"captured: Int, refunded: Int, attempts: Int counter" ())
  in
  Alcotest.(check bool)
    "a counter changes the hash" false
    (Ears.Spec_hash.hash without = Ears.Spec_hash.hash counted)

let () =
  Alcotest.run "field roles (FIND-07)"
    [
      ( "roles",
        [
          Alcotest.test_case "money and bounds are invariants" `Quick test_roles_are_rules;
          Alcotest.test_case "a consistent spec is proved" `Quick test_consistent_spec_proved;
          Alcotest.test_case "a bound violated" `Quick test_bound_violated;
          Alcotest.test_case "a counter decreases" `Quick test_counter_decreases;
          Alcotest.test_case "bad roles" `Quick test_bad_roles;
          Alcotest.test_case "questions a role answers" `Quick test_questions_decided;
          Alcotest.test_case "the hash" `Quick test_hash;
        ] );
    ]
