(* The review document: golden output, every example checked against the
   rule it illustrates, the JSON shape, and the command *)

module Ts = Smt.Transition_system
module F = Ears.Finding

let wallet =
  {|domain Wallet {
  entity Wallet { balance: Int, frozen: Bool }
  states { Open, Frozen, Closed }
  initial Open where balance == 0 and not frozen
  terminal Closed
  events { Deposit(amount: Int), Withdraw(amount: Int), Freeze, Close }
  commands { Credit(amount: Int), Debit(amount: Int) }
}

[W-01] Every Wallet shall have balance >= 0.
[W-02] While in Frozen, Wallet shall have frozen.

[W-03] When Deposit(amount) occurs,
       if status == Open and amount > 0,
       the system shall stay in Open
       and set balance = balance + amount
       and emit Credit(amount).

[W-04] When Withdraw(amount) occurs,
       if status == Open and amount > 0 and amount <= balance,
       the system shall stay in Open
       and set balance = balance - amount
       and emit Debit(amount).

[W-05] When Withdraw(amount) occurs,
       if status == Open and amount <= 0,
       the system shall reject with "a withdrawal must be positive".

[W-06] When Freeze() occurs,
       if status == Open,
       the system shall transition to Frozen
       and set frozen = true.

[W-07] When Close() occurs,
       if status == Open and balance == 0,
       the system shall transition to Closed.
|}

(* Two invariants that cannot both hold: lint stops before any example *)
let contradictory =
  {|domain Lamp {
  entity Lamp { level: Int }
  states { Off, On }
  initial Off where level == 0
  events { Switch }
  commands { Glow }
}

[L-01] Every Lamp shall have level >= 1.
[L-02] Every Lamp shall have level <= 0.

[L-03] When Switch() occurs,
       if status == Off,
       the system shall transition to On
       and emit Glow.
|}

let parse source =
  match Ears.Parse.spec_of_string source with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

let review_of ?(depth = Smt.Bmc.default_depth) source =
  let spec = parse source in
  let { Lint.Z3_check.findings; evidence } = Lint.Z3_check.lint ~depth spec in
  (spec, Reports.Review.build ~depth ~source ~findings ~evidence spec)

let markdown ?depth source = Reports.Review.to_markdown (snd (review_of ?depth source))

let contains sub s =
  let n = String.length sub and m = String.length s in
  let rec at i = i + n <= m && (String.sub s i n = sub || at (i + 1)) in
  at 0

let check_golden name expected actual =
  if expected <> actual then
    Alcotest.failf "%s differs from the golden output; got:\n%s" name actual

let wallet_golden =
  {|# Wallet — review

**7 rules · 2 safety rules proved for all reachable states · 0 errors · 4 warnings**

## Findings

- **warning** `coverage-gap` `W-03` (line 13): Deposit in Open is unhandled for some inputs (no guard of W-03 holds), as the last step of the counterexample below shows; such inputs change nothing and emit nothing: handle them, or declare them with `shall reject with` or `shall ignore because`
  - witness: `amount = 0`
  - path from `status = Open, balance = 0, frozen = false`:
    1. `Deposit(amount = 0)` [unhandled: no rule matches]: (no state change)
- **warning** `coverage-gap` `W-04`, `W-05` (line 19): Withdraw in Open is unhandled for some inputs (no guard of W-04, W-05 holds), as the last step of the counterexample below shows; such inputs change nothing and emit nothing: handle them, or declare them with `shall reject with` or `shall ignore because`
  - witness: `balance = 0, amount = 1`
  - path from `status = Open, balance = 0, frozen = false`:
    1. `Withdraw(amount = 1)` [unhandled: no rule matches]: (no state change)
- **warning** `coverage-gap` `W-07` (line 34): Close in Open is unhandled for some inputs (no guard of W-07 holds), as the last step of the counterexample below shows; such inputs change nothing and emit nothing: handle them, or declare them with `shall reject with` or `shall ignore because`
  - witness: `balance = 1`
  - path from `status = Open, balance = 0, frozen = false`:
    1. `Deposit(amount = 1)` [W-03]: `balance: 0 -> 1`; emits `Credit(1)`
    2. `Close` [unhandled: no rule matches]: (no state change)
- **warning** `deadlock` (line 4): Frozen has no way out: no transition can fire in it, and the counterexample below reaches it; declare it `terminal` if the lifecycle ends there, or add a transition out of it
  - path from `status = Open, balance = 0, frozen = false`:
    1. `Freeze` [W-06]: `status: Open -> Frozen`, `frozen: false -> true`

## Rules

Each transition rule has one example found by the solver: the event with its params, the resulting state and the commands emitted. Its start state is reached from the initial state unless marked "(satisfies invariants)".

### All states

- **W-01** `Every Wallet shall have balance >= 0.` — *proved for all reachable states*

### Open

- **W-03** `When Deposit(amount) occurs, if status == Open and amount > 0, the system shall stay in Open and set balance = balance + amount and emit Credit(amount).`
  - e.g. `Open, balance = 0 → Deposit(amount = 1) → Open (balance = 1); emits Credit(1)`
- **W-04** `When Withdraw(amount) occurs, if status == Open and amount > 0 and amount <= balance, the system shall stay in Open and set balance = balance - amount and emit Debit(amount).`
  - e.g. `Open, balance = 1 → Withdraw(amount = 1) → Open (balance = 0); emits Debit(1)`
- **W-05** `When Withdraw(amount) occurs, if status == Open and amount <= 0, the system shall reject with "a withdrawal must be positive".`
- **W-06** `When Freeze() occurs, if status == Open, the system shall transition to Frozen and set frozen = true.`
  - e.g. `Open, frozen = false → Freeze → Frozen (frozen = true); emits nothing`
- **W-07** `When Close() occurs, if status == Open and balance == 0, the system shall transition to Closed.`
  - e.g. `Open, balance = 0 → Close → Closed; emits nothing`

### Frozen

- **W-02** `While in Frozen, Wallet shall have frozen.` — *proved for all reachable states*

## State × event

| State | `Deposit` | `Withdraw` | `Freeze` | `Close` |
| --- | --- | --- | --- | --- |
| Open (initial) | `W-03` stay ⚠ | `W-04` stay<br>`W-05` reject ⚠ | `W-06` → Frozen | `W-07` → Closed ⚠ |
| Frozen | — | — | — | — |
| Closed (terminal) | — | — | — | — |

→ State: transition · stay: a transition that keeps the state · reject · ignore · —: no rule handles the event in that state · ⚠: some inputs fall through the rules' guards

## Lifecycle

```mermaid
stateDiagram-v2
    [*] --> Open
    Open --> Open: Deposit [W-03]
    Open --> Open: Withdraw [W-04]
    Open --> Frozen: Freeze [W-06]
    Open --> Closed: Close [W-07]
```
|}

let contradictory_golden =
  {|# Lamp — review

**3 rules · 2 safety rules not checked · 1 error · 0 warnings**

## Findings

- **error** `contradiction` `L-01`, `L-02` (line 9): static invariants are mutually unsatisfiable (unsat core shown); remaining checks skipped because they would hold vacuously

## Rules

Examples are not shown: the checks did not run to the end, so fix the errors above first.

### All states

- **L-01** `Every Lamp shall have level >= 1.`
- **L-02** `Every Lamp shall have level <= 0.`

### Off

- **L-03** `When Switch() occurs, if status == Off, the system shall transition to On and emit Glow.`

## State × event

| State | `Switch` |
| --- | --- |
| Off (initial) | `L-03` → On |
| On | — |

→ State: transition · stay: a transition that keeps the state · reject · ignore · —: no rule handles the event in that state

## Lifecycle

```mermaid
stateDiagram-v2
    [*] --> Off
    Off --> On: Switch [L-03]
```
|}

let test_golden_wallet () = check_golden "wallet" wallet_golden (markdown wallet)

let test_golden_without_examples () =
  check_golden "contradictory" contradictory_golden (markdown contradictory)

(* With no path search, every start state only satisfies the invariants,
   and the document says so *)
let test_unreached_examples_are_marked () =
  let marked =
    String.split_on_char '\n' (markdown ~depth:0 wallet)
    |> List.filter (contains "(satisfies invariants)`")
  in
  Alcotest.(check int) "one per transition rule" 4 (List.length marked);
  Alcotest.(check int)
    "none when paths are searched" 0
    (List.length
       (List.filter
          (contains "(satisfies invariants)`")
          (String.split_on_char '\n' (markdown wallet))))

(* --- Every example satisfies its rule --- *)

(* The Z3 term of a witness value; collections are not pinned *)
let term_of sym (ty : Ears.Ast.ty) (v : F.value) =
  let ctx = Smt.Symbolic.context sym in
  match (ty, v) with
  | _, Int n -> Some (Z3.Arithmetic.Integer.mk_numeral_i ctx n)
  | _, Bool b -> Some (Z3.Boolean.mk_val ctx b)
  | _, String s -> Some (Z3.Seq.mk_string ctx s)
  | _, State s -> Some (Smt.Symbolic.state_value sym s)
  | _, Enum (name, value) ->
      let rec index i = function
        | [] -> None
        | v :: rest -> if v = value then Some i else index (i + 1) rest
      in
      Option.map
        (List.nth (Smt.Symbolic.enum_values sym name))
        (index 0 (Ears.Ast.enum_values (Smt.Symbolic.spec sym) name))
  | _, (Set _ | Map _ | Opaque _) -> None

let pin sym state ~types witness =
  let ctx = Smt.Symbolic.context sym in
  List.filter_map
    (fun (name, v) ->
      match List.assoc_opt name types with
      | None -> None
      | Some ty ->
          Option.map
            (fun t -> Z3.Boolean.mk_eq ctx (Smt.Symbolic.field state name) t)
            (term_of sym ty v))
    witness

(* Replay the example through the transition system: from the pre-state,
   the step's event and params make exactly this rule fire, and lead to the
   post-state and the commands shown, whatever the collection fields hold *)
let replay_example ts (spec : Ears.Ast.spec) rule_id (ex : Smt.Example.t) =
  let sym = Ts.symbolic ts in
  let ctx = Smt.Symbolic.context sym in
  let pre = Smt.Symbolic.fresh_state sym ~tag:"pre" in
  let step = Ts.fresh_step ts ~tag:"x" in
  let declared =
    match Ears.Ast.find_signature ex.step.event spec.events with
    | Some s -> s.sig_params
    | None -> Alcotest.failf "%s: undeclared event %s" rule_id ex.step.event
  in
  let given =
    pin sym pre ~types:spec.fields ex.pre
    @ List.filter_map
        (fun (p, v) ->
          Option.bind (List.assoc_opt p declared) (fun ty ->
              Option.map
                (fun t -> Z3.Boolean.mk_eq ctx (List.assoc p (Ts.params_of step ex.step.event)) t)
                (term_of sym ty v)))
        ex.step.params
    (* The pure functions return what the example says they do *)
    @ List.map
        (fun (c : F.call) ->
          let literal : F.value -> Ears.Ast.expr = function
            | Int n -> IntLit n
            | Bool b -> BoolLit b
            | Enum (e, v) -> EnumLit (e, v)
            | (String _ | State _ | Set _ | Map _ | Opaque _) as v ->
                Alcotest.failf "%s: a call has the value %s" rule_id (F.string_of_value v)
          in
          Smt.Symbolic.lower sym pre []
            (BinOp (Eq, Call (c.fn, List.map literal c.args), literal c.result)))
        ex.step.calls
    @ [ Ts.event_is ts step ex.step.event; Ts.well_formed ts step ]
    @ Smt.Symbolic.domain_axioms sym pre
    @ List.map snd (Smt.Symbolic.invariants sym pre)
  in
  let solver () =
    let s = Z3.Solver.mk_simple_solver ctx in
    Z3.Solver.add s given;
    s
  in
  let post = Ts.post ts pre step rule_id in
  let post_equal = pin sym post ~types:spec.fields ex.step.state in
  let emitted =
    List.concat_map
      (fun (c : F.emitted) ->
        let fields = (Option.get (Ears.Ast.find_signature c.command spec.commands)).sig_params in
        List.filter_map
          (fun (em : Ts.emission) ->
            if em.rule_id = rule_id && em.command = c.command then
              Some
                (Z3.Boolean.mk_and ctx
                   (List.concat
                      (List.map2
                         (fun ((_, ty), (_, v)) arg ->
                           match term_of sym ty v with
                           | Some t -> [ Z3.Boolean.mk_eq ctx arg t ]
                           | None -> [])
                         (List.combine fields c.args) em.args)))
            else None)
          (Ts.emissions ts pre step))
      ex.step.commands
  in
  let expect what status extra =
    let s = solver () in
    Z3.Solver.add s extra;
    if Z3.Solver.check s [] <> status then Alcotest.failf "%s: %s" rule_id what
  in
  expect "the rule does not fire" Z3.Solver.SATISFIABLE [ Ts.fires ts pre step rule_id ];
  expect "the post-state differs" Z3.Solver.UNSATISFIABLE
    [ Ts.fires ts pre step rule_id; Z3.Boolean.mk_not ctx (Z3.Boolean.mk_and ctx post_equal) ];
  expect "the commands differ" Z3.Solver.UNSATISFIABLE
    [ Ts.fires ts pre step rule_id; Z3.Boolean.mk_not ctx (Z3.Boolean.mk_and ctx emitted) ];
  Alcotest.(check string) (rule_id ^ " outcome") rule_id (F.string_of_step_outcome ex.step.outcome)

let transition_rules (spec : Ears.Ast.spec) =
  List.filter_map
    (fun (r : Ears.Ast.rule) ->
      match r.kind with
      | EventDriven { outcome = Transition _; _ } -> Some r.id
      | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    spec.rules

let check_examples ?(imported_specs = []) ~depth (spec : Ears.Ast.spec) =
  let ts = Ts.create (Smt.Symbolic.create ~imported_specs spec) in
  let ids = transition_rules spec in
  let found = Smt.Example.for_rules ts ~depth ids in
  List.iter
    (fun id ->
      match List.assoc id found with
      | Some ex -> replay_example ts spec id ex
      | None -> Alcotest.failf "%s: no example for a rule that can fire" id)
    ids;
  List.length ids

let test_examples_wallet () =
  let spec = parse wallet in
  Alcotest.(check int) "reached" 4 (check_examples ~depth:8 spec);
  Alcotest.(check int) "satisfying the invariants only" 4 (check_examples ~depth:0 spec)

(* Several strings satisfy each guard: the example shows the shortest, then
   the least over the fixed alphabet, whatever the solver would pick *)
let labels =
  {|domain Labels {
  entity Item { tag: String, note: String }
  states { Open, Done }
  initial Open where tag == "" and note == ""
  terminal Done
  events { Label(name: String), Finish }
  commands { Noop }
}

[L-01] When Label(name) occurs,
       if status == Open and name != "" and name != "0",
       the system shall stay in Open
       and set tag = name.

[L-02] When Finish occurs,
       if status == Open and tag != "" and tag != "0",
       the system shall transition to Done.
|}

let example_strings source =
  let spec = parse source in
  let ts = Ts.create (Smt.Symbolic.create spec) in
  List.concat_map
    (fun (_, ex) ->
      match ex with
      | Some (ex : Smt.Example.t) ->
          List.filter_map (function _, F.String s -> Some s | _ -> None) (ex.pre @ ex.step.params)
      | None -> [])
    (Smt.Example.for_rules ts ~depth:8 (transition_rules spec))

let test_examples_minimal_strings () =
  let strings = example_strings labels in
  Alcotest.(check bool) "strings shown" true (strings <> []);
  List.iter
    (fun s ->
      Alcotest.(check bool)
        (Printf.sprintf "%S is empty or the least one-character string" s)
        true
        (s = "" || s = "1"))
    strings;
  Alcotest.(check (list string)) "repeatable" strings (example_strings labels)

(* A two-state trace of the example, replayed by the trace evaluator,
   which shares no code with the transition system: the pre-state is not
   initial, but the step must be legal *)
let itf_value : F.value -> Yojson.Safe.t = function
  | Int n -> `Assoc [ ("#bigint", `String (string_of_int n)) ]
  | Bool b -> `Bool b
  | String s -> `String s
  | State s -> `Assoc [ ("tag", `String s) ]
  | Enum _ | Set _ | Map _ | Opaque _ -> `Null

let itf_state index witness commands : Yojson.Safe.t =
  `Assoc
    [
      ("#meta", `Assoc [ ("index", `Int index) ]);
      ("current", `Assoc (List.map (fun (name, v) -> (name, itf_value v)) witness));
      ( "lastEmitted",
        `Assoc
          [
            ( "#set",
              `List
                (List.map (fun (c : F.emitted) -> `Assoc [ ("tag", `String c.command) ]) commands)
            );
          ] );
    ]

let test_examples_replay_as_traces () =
  let spec = parse wallet in
  let ts = Ts.create (Smt.Symbolic.create spec) in
  List.iter
    (fun (id, example) ->
      let ex = Option.get example in
      let trace =
        `Assoc
          [
            ("vars", `List [ `String "current"; `String "lastEmitted" ]);
            ( "states",
              `List
                [ itf_state 0 ex.Smt.Example.pre []; itf_state 1 ex.step.state ex.step.commands ] );
          ]
      in
      match Traces.Trace.verify_trace spec (Yojson.Safe.to_string trace) with
      | Ok _ -> ()
      | Error violations ->
          let others =
            List.filter (function Traces.Trace.NotInitial _ -> false | _ -> true) violations
          in
          if others <> [] then
            Alcotest.failf "%s: %s" id
              (String.concat "; " (List.map Traces.Trace.string_of_violation others)))
    (Smt.Example.for_rules ts ~depth:8 (transition_rules spec))

(* The examples of every spec under examples/ *)
let test_examples_of_example_specs () =
  let examples_dir = "../examples" in
  let rec walk dir =
    Sys.readdir dir |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun name ->
        let path = Filename.concat dir name in
        if Sys.is_directory path then walk path
        else if Filename.check_suffix name ".orthos" then [ path ]
        else [])
  in
  List.iter
    (fun path ->
      let spec =
        match Ears.Parse.spec_of_file path with
        | Ok spec -> spec
        | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:path e)
      in
      let imported_specs =
        List.map
          (fun (imp : Ears.Ast.import_decl) ->
            match
              Ears.Parse.spec_of_file (Filename.concat (Filename.dirname path) imp.import_path)
            with
            | Ok s -> (imp.import_alias, s)
            | Error e -> Alcotest.failf "%s" (Ears.Parse.string_of_error ~file:path e))
          spec.imports
      in
      ignore (check_examples ~imported_specs ~depth:Smt.Bmc.default_depth spec))
    (walk examples_dir)

(* Named predicates are listed, and rules keep calling them by name *)
(* Heating only below 2 keeps n below 4 in Hot, so Alarm never fires
   there: Spacer proves it with an invariant the spec does not state *)
let alarm =
  {|domain F {
  entity F { n: Int }
  states { Open, Hot }
  initial Open where n == 0
  events { Inc, Heat, Ping }
  commands { Alarm }
}

[F-01] While in Hot, an F shall not emit Alarm.

[F-02] When Inc occurs, if status == Open,
       the system shall stay in Open and set n = n + 1.

[F-03] When Heat occurs, if status == Open and n < 2,
       the system shall transition to Hot.

[F-04] When Ping occurs, if status == Hot and n >= 4,
       the system shall stay in Hot and emit Alarm.
|}

let test_spacer_evidence () =
  let md = markdown ~depth:2 alarm in
  Alcotest.(check bool)
    "summary says how" true
    (contains "1 safety rule proved for all reachable states (1 by Spacer)" md);
  Alcotest.(check bool)
    "the rule says how" true
    (contains "— *proved for all reachable states by Spacer*" md);
  let _, review = review_of ~depth:2 alarm in
  let json = Reports.Review.to_json ~file:"alarm.orthos" review in
  let open Yojson.Safe.Util in
  let rule = List.hd (json |> member "rules" |> to_list) in
  Alcotest.(check string)
    "method" "spacer"
    (rule |> member "evidence" |> member "method" |> to_string);
  let inv = rule |> member "suggestion" |> member "invariant" |> to_string in
  Alcotest.(check bool)
    "the suggestion under the rule" true
    (contains ("  - suggested invariant: `" ^ inv ^ "`") md);
  (* Adding the suggested invariant makes F-01 1-step inductive across Z3 versions *)
  let with_inv = alarm ^ Printf.sprintf "\n[F-05] Every F shall have %s.\n" inv in
  let _, review_with_inv = review_of ~depth:2 with_inv in
  let json_with_inv = Reports.Review.to_json ~file:"alarm.orthos" review_with_inv in
  Alcotest.(check int)
    "proved locally with suggestion" 0
    (json_with_inv |> member "summary" |> member "proved_by_spacer" |> to_int);
  Alcotest.(check int)
    "proved by Spacer" 1
    (json |> member "summary" |> member "proved_by_spacer" |> to_int)

let test_definitions_and_enums () =
  let source =
    {|domain Lamp {
  enum Mode { Warm, Cold }
  entity Lamp { mode: Mode, level: Int, max_level: Int }
  states { Off, On }
  initial Off where level == 0 and max_level >= 1
  events { Switch(m: Mode, l: Int), Dim }
  commands { }
  define allowed(l: Int) = 0 <= l and l <= max_level
}

[L-01] Every Lamp shall have level >= 0.
[L-10] When Switch(m: Mode, l: Int) occurs, if allowed(l),
       the system shall transition to On and set mode = m, level = l.
[L-11] When Switch(m: Mode, l: Int) occurs, if not allowed(l),
       the system shall reject with "the level is out of range".
[L-12] When Dim occurs, if status == On,
       the system shall transition to Off and set level = 0.
|}
  in
  let md = markdown source in
  Alcotest.(check bool) "definitions section" true (contains "## Definitions" md);
  Alcotest.(check bool) "a definition" true (contains "- **allowed(l: Int)**" md);
  Alcotest.(check bool) "rule text keeps the call" true (contains "if not allowed(l)" md);
  Alcotest.(check bool) "enum values in an example" true (contains "mode = Mode::Warm" md)

(* The same document every time *)
let test_deterministic () = Alcotest.(check string) "stable" (markdown wallet) (markdown wallet)

(* --- JSON and the command --- *)

let orthos = "../bin/main.exe"

let run args =
  let out = Filename.temp_file "orthos_review" ".out"
  and err = Filename.temp_file "orthos_review" ".err" in
  let code = Sys.command (Filename.quote_command orthos ~stdout:out ~stderr:err args) in
  ( code,
    In_channel.with_open_bin out In_channel.input_all,
    In_channel.with_open_bin err In_channel.input_all )

let temp_spec source =
  let path = Filename.temp_file "orthos_review" ".orthos" in
  Out_channel.with_open_bin path (fun oc -> output_string oc source);
  path

module J = Yojson.Safe.Util

let contains sub s =
  let n = String.length sub in
  let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
  go 0

(* --questions adds the questions and the unstated guarantees; without it
   the document has neither *)
let test_questions_sections () =
  let spec =
    temp_spec
      "domain Gate {\n\
      \  entity Gate { opened: Int }\n\
      \  states { Shut, Open }\n\
      \  initial Shut where opened == 0\n\
      \  events { Lift, Drop }\n\
      \  commands { Beep }\n\
       }\n\n\
       [G-01] When Lift occurs, if status == Shut,\n\
      \       the system shall transition to Open and set opened = opened + 1 and emit Beep.\n\
       [G-02] When Drop occurs, if status == Open,\n\
      \       the system shall transition to Shut.\n"
  in
  let _, plain, _ = run [ "doc"; "--as"; "review"; spec ] in
  Alcotest.(check bool) "not by default" false (contains "## Questions for the author" plain);
  let code, md, err = run [ "doc"; "--as"; "review"; spec; "--questions" ] in
  if code <> 0 then Alcotest.failf "exit %d: %s" code err;
  Alcotest.(check bool) "the questions" true (contains "## Questions for the author" md);
  Alcotest.(check bool)
    "a question with its suggested rule" true
    (contains "**Can Beep be emitted twice for one entity?** yes" md
    && contains "`[G-03] After Beep is emitted, the system shall never emit Beep.`" md);
  Alcotest.(check bool) "the guarantees" true (contains "## Unstated guarantees" md);
  Alcotest.(check bool)
    "a guarantee" true
    (contains "While in Shut, Gate shall have" md
    || contains "Every Gate shall have opened >= 0." md);
  let _, json, _ = run [ "doc"; "--as"; "review"; spec; "--questions"; "--format"; "json" ] in
  let doc = Yojson.Safe.from_string json in
  Alcotest.(check string)
    "in JSON" "questions"
    J.(doc |> member "questions" |> member "command" |> to_string)

let test_json_shape () =
  let code, out, _ = run [ "doc"; "--as"; "review"; temp_spec wallet; "--format"; "json" ] in
  Alcotest.(check int) "exit status" 0 code;
  let doc = Yojson.Safe.from_string out in
  Alcotest.(check int) "version" 1 J.(doc |> member "version" |> to_int);
  Alcotest.(check string) "command" "review" J.(doc |> member "command" |> to_string);
  Alcotest.(check string) "domain" "Wallet" J.(doc |> member "domain" |> to_string);
  Alcotest.(check bool) "examples computed" true J.(doc |> member "examples" |> to_bool);
  let summary = J.member "summary" doc in
  List.iter
    (fun (key, expected) -> Alcotest.(check int) key expected J.(summary |> member key |> to_int))
    [
      ("rules", 7);
      ("errors", 0);
      ("warnings", 4);
      ("notes", 0);
      ("proved", 2);
      ("bounded", 0);
      ("violated", 0);
      ("depth", 8);
    ];
  (* findings reuse the lint report's encoding; gaps name their table cell *)
  let gap =
    List.find
      (fun f -> J.(f |> member "kind" |> to_string) = "coverage-gap")
      J.(doc |> member "findings" |> to_list)
  in
  Alcotest.(check string) "gap state" "Open" J.(gap |> member "state" |> to_string);
  Alcotest.(check string) "gap event" "Deposit" J.(gap |> member "event" |> to_string);
  let rules = J.(doc |> member "rules" |> to_list) in
  Alcotest.(check (list string))
    "rule order"
    [ "W-01"; "W-02"; "W-03"; "W-04"; "W-05"; "W-06"; "W-07" ]
    (List.map J.(fun r -> r |> member "id" |> to_string) rules);
  let rule id = List.find (fun r -> J.(r |> member "id" |> to_string) = id) rules in
  let invariant = rule "W-01" in
  Alcotest.(check string) "invariant kind" "invariant" J.(invariant |> member "kind" |> to_string);
  Alcotest.(check string)
    "evidence" "proved"
    J.(invariant |> member "evidence" |> member "level" |> to_string);
  Alcotest.(check bool) "an invariant has no example" true (J.member "example" invariant = `Null);
  let reject = rule "W-05" in
  Alcotest.(check string) "outcome" "reject" J.(reject |> member "outcome" |> to_string);
  Alcotest.(check string)
    "reason" "a withdrawal must be positive"
    J.(reject |> member "reason" |> to_string);
  Alcotest.(check bool) "a reject has no example" true (J.member "example" reject = `Null);
  let deposit = rule "W-03" in
  Alcotest.(check string)
    "text as written"
    "When Deposit(amount) occurs, if status == Open and amount > 0, the system shall stay in Open \
     and set balance = balance + amount and emit Credit(amount)."
    J.(deposit |> member "text" |> to_string);
  let example = J.member "example" deposit in
  Alcotest.(check string) "origin" "reached" J.(example |> member "origin" |> to_string);
  let step = J.member "step" example in
  Alcotest.(check string) "event" "Deposit" J.(step |> member "event" |> to_string);
  Alcotest.(check string) "rule" "W-03" J.(step |> member "rule" |> to_string);
  Alcotest.(check (list string))
    "command" [ "Credit" ]
    (List.map J.(fun c -> c |> member "name" |> to_string) J.(step |> member "commands" |> to_list));
  Alcotest.(check (list string))
    "pre fields" [ "status"; "balance"; "frozen" ]
    (List.map J.(fun f -> f |> member "name" |> to_string) J.(example |> member "pre" |> to_list));
  let table = J.member "table" doc in
  Alcotest.(check (list string))
    "events"
    [ "Deposit"; "Withdraw"; "Freeze"; "Close" ]
    J.(table |> member "events" |> to_list |> List.map to_string);
  Alcotest.(check (list string))
    "terminal" [ "Closed" ]
    J.(table |> member "terminal" |> to_list |> List.map to_string);
  Alcotest.(check int) "cells" 12 J.(table |> member "cells" |> to_list |> List.length);
  let cell =
    List.find
      (fun c ->
        J.(c |> member "state" |> to_string) = "Open"
        && J.(c |> member "event" |> to_string) = "Withdraw")
      J.(table |> member "cells" |> to_list)
  in
  Alcotest.(check bool) "cell gap" true J.(cell |> member "gap" |> to_bool);
  Alcotest.(check (list string))
    "cell handling" [ "stay"; "reject" ]
    (List.map
       J.(fun h -> h |> member "handling" |> to_string)
       J.(cell |> member "rules" |> to_list));
  Alcotest.(check bool) "diagram" true (String.length J.(doc |> member "diagram" |> to_string) > 0)

let test_cli_markdown_and_exit_status () =
  let path = temp_spec wallet in
  let out = Filename.temp_file "orthos_review" ".md" in
  let code, stdout, _ = run [ "doc"; "--as"; "review"; path; "-o"; out ] in
  Alcotest.(check int) "exit status" 0 code;
  Alcotest.(check string) "nothing on stdout" "" stdout;
  Alcotest.(check string)
    "the file is the document" (markdown wallet)
    (In_channel.with_open_bin out In_channel.input_all);
  (* a spec with errors still gets its review, and a failing status *)
  let code, stdout, _ = run [ "doc"; "--as"; "review"; temp_spec contradictory ] in
  Alcotest.(check int) "errors fail the run" 1 code;
  Alcotest.(check string) "document" contradictory_golden stdout

(* A flag of another document is refused, never ignored *)
let test_cli_flags_of_another_document () =
  let path = temp_spec wallet in
  List.iter
    (fun (args, flag) ->
      let code, _, err = run (("doc" :: args) @ [ path ]) in
      Alcotest.(check bool) (flag ^ " is refused") true (code <> 0 && contains flag err))
    [
      ([ "--questions" ], "--questions");
      ([ "--format"; "json" ], "--format");
      ([ "--as"; "diagram"; "--depth"; "3" ], "--depth");
      ([ "--as"; "review"; "--no-validate" ], "--no-validate");
      ([ "--as"; "assurance"; "--questions" ], "--questions");
    ]

let () =
  Alcotest.run "orthos doc --as review"
    [
      ( "golden",
        [
          Alcotest.test_case "wallet" `Quick test_golden_wallet;
          Alcotest.test_case "no examples after errors" `Quick test_golden_without_examples;
          Alcotest.test_case "unreached start states are marked" `Quick
            test_unreached_examples_are_marked;
          Alcotest.test_case "definitions and enums" `Quick test_definitions_and_enums;
          Alcotest.test_case "Spacer evidence and suggestions" `Quick test_spacer_evidence;
          Alcotest.test_case "deterministic" `Quick test_deterministic;
        ] );
      ( "examples",
        [
          Alcotest.test_case "satisfy their rule" `Quick test_examples_wallet;
          Alcotest.test_case "strings are minimal" `Quick test_examples_minimal_strings;
          Alcotest.test_case "replay as traces" `Quick test_examples_replay_as_traces;
          Alcotest.test_case "of every example spec" `Quick test_examples_of_example_specs;
          Alcotest.test_case "CLI: flags of another document" `Quick
            test_cli_flags_of_another_document;
        ] );
      ( "output",
        [
          Alcotest.test_case "JSON shape" `Quick test_json_shape;
          Alcotest.test_case "questions" `Quick test_questions_sections;
          Alcotest.test_case "command" `Quick test_cli_markdown_and_exit_status;
        ] );
    ]
