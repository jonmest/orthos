open Ears.Ast

type expected_outcome = ExpTransitioned | ExpRejected | ExpIgnored | ExpUnhandled

type assertion =
  | AssertOutcome of expected_outcome
  | AssertRule of string
  | AssertField of string * Trace.value
  | AssertEmits of string list

type step_call = { event : string; params : (string * Trace.value) list }

type scenario = {
  name : string;
  given : (string * Trace.value) list;
  steps : step_call list;
  assertions : assertion list;
}

type outcome = Pass | Fail of string list
type run_result = { scenario : scenario; outcome : outcome }

(* --- Formatting --- *)

let string_of_expected_outcome = function
  | ExpTransitioned -> "transitioned"
  | ExpRejected -> "rejected"
  | ExpIgnored -> "ignored"
  | ExpUnhandled -> "unhandled"

let format_value = function
  | Trace.VInt n -> string_of_int n
  | Trace.VBool b -> string_of_bool b
  | Trace.VString s -> Printf.sprintf "%S" s
  | Trace.VState s | Trace.VEnum s -> s
  | Trace.VSet _ | Trace.VMap _ -> "{}"

let format_kv_list kvs =
  String.concat ", " (List.map (fun (k, v) -> k ^ " = " ^ format_value v) kvs)

let format_assertion = function
  | AssertOutcome o -> "outcome == " ^ string_of_expected_outcome o
  | AssertRule r -> "rule == " ^ r
  | AssertField (k, v) -> k ^ " == " ^ format_value v
  | AssertEmits cmds -> "emits " ^ String.concat ", " cmds

let to_string (s : scenario) =
  let buf = Buffer.create 256 in
  Printf.bprintf buf "scenario %S:\n" s.name;
  Printf.bprintf buf "  given { %s }\n" (format_kv_list s.given);
  List.iter
    (fun (st : step_call) ->
      if st.params = [] then Printf.bprintf buf "  when %s\n" st.event
      else Printf.bprintf buf "  when %s(%s)\n" st.event (format_kv_list st.params))
    s.steps;
  if s.assertions <> [] then
    Printf.bprintf buf "  then %s\n"
      (String.concat " and " (List.map format_assertion s.assertions));
  Buffer.contents buf

(* --- Parser --- *)

type tok =
  | Ident of string
  | Str of string
  | Int of int
  | LBrace
  | RBrace
  | LParen
  | RParen
  | Colon
  | Comma
  | Eq2
  | Eq
  | Eof

exception Parse_err of string

let fail fmt = Printf.ksprintf (fun s -> raise (Parse_err s)) fmt

let tokenize src =
  let len = String.length src in
  let i = ref 0 in
  let acc = ref [] in
  let is_id_start = function 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false in
  let is_id_char = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' -> true
    | _ -> false
  in
  let is_digit = function '0' .. '9' -> true | _ -> false in
  let peek off = if !i + off < len then Some src.[!i + off] else None in
  let emit t = acc := t :: !acc in
  while !i < len do
    match src.[!i] with
    | ' ' | '\t' | '\r' | '\n' -> incr i
    | '/' when peek 1 = Some '/' ->
        i := !i + 2;
        while !i < len && src.[!i] <> '\n' do
          incr i
        done
    | '#' ->
        while !i < len && src.[!i] <> '\n' do
          incr i
        done
    | '{' ->
        emit LBrace;
        incr i
    | '}' ->
        emit RBrace;
        incr i
    | '(' ->
        emit LParen;
        incr i
    | ')' ->
        emit RParen;
        incr i
    | ':' ->
        emit Colon;
        incr i
    | ',' ->
        emit Comma;
        incr i
    | '=' when peek 1 = Some '=' ->
        emit Eq2;
        i := !i + 2
    | '=' ->
        emit Eq;
        incr i
    | '"' ->
        incr i;
        let buf = Buffer.create 32 in
        while !i < len && src.[!i] <> '"' do
          if src.[!i] = '\\' && !i + 1 < len then (
            incr i;
            (match src.[!i] with
            | 'n' -> Buffer.add_char buf '\n'
            | 't' -> Buffer.add_char buf '\t'
            | '"' -> Buffer.add_char buf '"'
            | '\\' -> Buffer.add_char buf '\\'
            | c -> Buffer.add_char buf c);
            incr i)
          else (
            Buffer.add_char buf src.[!i];
            incr i)
        done;
        if !i >= len then fail "unterminated string literal";
        incr i;
        emit (Str (Buffer.contents buf))
    | '-' when Option.map is_digit (peek 1) = Some true -> (
        let start = !i in
        incr i;
        while !i < len && is_digit src.[!i] do
          incr i
        done;
        let raw = String.sub src start (!i - start) in
        match int_of_string_opt raw with
        | Some n -> emit (Int n)
        | None -> fail "integer out of range: %s" raw)
    | c when is_digit c -> (
        let start = !i in
        while !i < len && is_digit src.[!i] do
          incr i
        done;
        let raw = String.sub src start (!i - start) in
        match int_of_string_opt raw with
        | Some n -> emit (Int n)
        | None -> fail "integer out of range: %s" raw)
    | c when is_id_start c ->
        let start = !i in
        while !i < len && is_id_char src.[!i] do
          incr i
        done;
        emit (Ident (String.sub src start (!i - start)))
    | c -> fail "unexpected character %C in scenario" c
  done;
  emit Eof;
  Array.of_list (List.rev !acc)

type cursor = { toks : tok array; mutable pos : int }

let cur c = if c.pos < Array.length c.toks then c.toks.(c.pos) else Eof
let next c = if c.pos < Array.length c.toks then c.pos <- c.pos + 1
let expect c t = if cur c = t then next c else fail "unexpected token in scenario"

let expect_ident c =
  match cur c with
  | Ident s ->
      next c;
      s
  | Str _ | Int _ | LBrace | RBrace | LParen | RParen | Colon | Comma | Eq2 | Eq | Eof ->
      fail "expected identifier in scenario"

let expect_kw c kw =
  match cur c with
  | Ident s when s = kw -> next c
  | Ident _ | Str _ | Int _ | LBrace | RBrace | LParen | RParen | Colon | Comma | Eq2 | Eq | Eof ->
      fail "expected keyword %S in scenario" kw

let expect_str c =
  match cur c with
  | Str s ->
      next c;
      s
  | Ident _ | Int _ | LBrace | RBrace | LParen | RParen | Colon | Comma | Eq2 | Eq | Eof ->
      fail "expected string literal in scenario"

let parse_value c =
  match cur c with
  | Int n ->
      next c;
      Trace.VInt n
  | Str s ->
      next c;
      Trace.VString s
  | Ident "true" ->
      next c;
      Trace.VBool true
  | Ident "false" ->
      next c;
      Trace.VBool false
  | Ident s ->
      next c;
      (* Qualified enum/state like Slot::Primary -> Primary *)
      if cur c = Colon then (
        next c;
        expect c Colon;
        Trace.VState (expect_ident c))
      else Trace.VState s
  | LBrace ->
      next c;
      expect c RBrace;
      Trace.VSet []
  | RBrace | LParen | RParen | Colon | Comma | Eq2 | Eq | Eof ->
      fail "expected literal value in scenario"

let parse_kv_pairs c close_tok =
  let acc = ref [] in
  while cur c <> close_tok && cur c <> Eof do
    let k = expect_ident c in
    expect c Eq;
    let v = parse_value c in
    acc := (k, v) :: !acc;
    if cur c = Comma then next c
  done;
  expect c close_tok;
  List.rev !acc

let parse_assertion c =
  match cur c with
  | Ident "emits" ->
      next c;
      let cmds = ref [] in
      let rec loop () =
        cmds := expect_ident c :: !cmds;
        if cur c = Comma then (
          next c;
          loop ())
      in
      loop ();
      AssertEmits (List.rev !cmds)
  | Ident "outcome" ->
      next c;
      expect c Eq2;
      let o =
        match expect_ident c with
        | "transitioned" -> ExpTransitioned
        | "rejected" -> ExpRejected
        | "ignored" -> ExpIgnored
        | "unhandled" -> ExpUnhandled
        | other -> fail "unknown outcome %S" other
      in
      AssertOutcome o
  | Ident "rule" ->
      next c;
      expect c Eq2;
      let r =
        match cur c with
        | Str s ->
            next c;
            s
        | Ident s ->
            next c;
            s
        | Int _ | LBrace | RBrace | LParen | RParen | Colon | Comma | Eq2 | Eq | Eof ->
            fail "expected rule ID"
      in
      AssertRule r
  | Ident field ->
      next c;
      expect c Eq2;
      let v = parse_value c in
      AssertField (field, v)
  | Str _ | Int _ | LBrace | RBrace | LParen | RParen | Colon | Comma | Eq2 | Eq | Eof ->
      fail "expected assertion after `then`"

let parse_one c =
  expect_kw c "scenario";
  let name = expect_str c in
  expect c Colon;
  expect_kw c "given";
  expect c LBrace;
  let given = parse_kv_pairs c RBrace in
  let steps = ref [] in
  while cur c = Ident "when" do
    next c;
    let event = expect_ident c in
    let params =
      if cur c = LParen then (
        next c;
        parse_kv_pairs c RParen)
      else []
    in
    steps := { event; params } :: !steps
  done;
  let assertions = ref [] in
  if cur c = Ident "then" then (
    next c;
    let rec loop () =
      assertions := parse_assertion c :: !assertions;
      if cur c = Ident "and" then (
        next c;
        loop ())
    in
    loop ());
  { name; given; steps = List.rev !steps; assertions = List.rev !assertions }

let parse_string src =
  try
    let toks = tokenize src in
    let c = { toks; pos = 0 } in
    let acc = ref [] in
    while cur c <> Eof do
      acc := parse_one c :: !acc
    done;
    Ok (List.rev !acc)
  with Parse_err msg -> Error msg

(* --- Execution --- *)

let coerce_value_for_ty ty v =
  match (erase ty, v) with
  | TEnum _, Trace.VState s -> Trace.VEnum s
  | TMap _, Trace.VSet [] -> Trace.VMap []
  | ( (TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _),
      (VInt _ | VBool _ | VString _ | VState _ | VEnum _ | VSet _ | VMap _) ) ->
      v

let coerce_state (spec : spec) st =
  List.map
    (fun (k, v) ->
      match List.assoc_opt k spec.fields with
      | Some ty -> (k, coerce_value_for_ty ty v)
      | None -> (k, v))
    st

let coerce_params (spec : spec) ev ps =
  match find_signature ev spec.events with
  | None -> ps
  | Some sig_ ->
      List.map
        (fun (k, v) ->
          match List.assoc_opt k sig_.sig_params with
          | Some ty -> (k, coerce_value_for_ty ty v)
          | None -> (k, v))
        ps

let run_one (spec : spec) (sc : scenario) : run_result =
  let init_state = coerce_state spec sc.given in
  let rec eval_steps state last_res = function
    | [] -> Ok (state, last_res)
    | (st : step_call) :: rest -> (
        let params = coerce_params spec st.event st.params in
        match Trace.eval_step spec ~state ~event:st.event ~params with
        | Error err -> Error (Trace.string_of_eval_error err)
        | Ok res ->
            let next_st =
              match res with
              | Trace.StepTransitioned { state; _ }
              | Trace.StepRejected { state; _ }
              | Trace.StepIgnored { state; _ }
              | Trace.StepUnhandled { state } ->
                  state
            in
            eval_steps next_st (Some res) rest)
  in
  match eval_steps init_state None sc.steps with
  | Error msg -> { scenario = sc; outcome = Fail [ "evaluation error: " ^ msg ] }
  | Ok (final_state, last_res) ->
      let failures =
        List.filter_map
          (function
            | AssertOutcome exp -> (
                match last_res with
                | None -> Some "no `when` step executed to check outcome"
                | Some res ->
                    let actual =
                      match res with
                      | Trace.StepTransitioned _ -> ExpTransitioned
                      | Trace.StepRejected _ -> ExpRejected
                      | Trace.StepIgnored _ -> ExpIgnored
                      | Trace.StepUnhandled _ -> ExpUnhandled
                    in
                    if actual = exp then None
                    else
                      Some
                        (Printf.sprintf "expected outcome %s, got %s"
                           (string_of_expected_outcome exp)
                           (string_of_expected_outcome actual)))
            | AssertRule exp_rule -> (
                match last_res with
                | Some
                    ( Trace.StepTransitioned { rule; _ }
                    | Trace.StepRejected { rule; _ }
                    | Trace.StepIgnored { rule; _ } ) ->
                    if rule = exp_rule then None
                    else Some (Printf.sprintf "expected rule %s, got %s" exp_rule rule)
                | Some (Trace.StepUnhandled _) ->
                    Some (Printf.sprintf "expected rule %s, got unhandled" exp_rule)
                | None -> Some "no `when` step executed to check rule")
            | AssertField (k, exp_v) -> (
                let exp_v =
                  match List.assoc_opt k spec.fields with
                  | Some ty -> coerce_value_for_ty ty exp_v
                  | None -> exp_v
                in
                match List.assoc_opt k final_state with
                | None -> Some (Printf.sprintf "field %s missing in final state" k)
                | Some actual_v ->
                    if Trace.equal_value actual_v exp_v then None
                    else
                      Some
                        (Printf.sprintf "expected %s == %s, got %s" k (Trace.string_of_value exp_v)
                           (Trace.string_of_value actual_v)))
            | AssertEmits exp_cmds -> (
                match last_res with
                | Some (Trace.StepTransitioned { commands; _ }) ->
                    let actual =
                      List.map (fun (c : Trace.emitted_command) -> c.cmd_name) commands
                    in
                    if actual = exp_cmds then None
                    else
                      Some
                        (Printf.sprintf "expected emits [%s], got [%s]"
                           (String.concat ", " exp_cmds) (String.concat ", " actual))
                | Some (Trace.StepRejected _ | StepIgnored _ | StepUnhandled _) ->
                    if exp_cmds = [] then None
                    else
                      Some
                        (Printf.sprintf "expected emits [%s], got non-transition outcome"
                           (String.concat ", " exp_cmds))
                | None -> Some "no `when` step executed to check emits"))
          sc.assertions
      in
      let outcome = if failures = [] then Pass else Fail failures in
      { scenario = sc; outcome }

let run_all spec scenarios = List.map (run_one spec) scenarios

(* --- FLOW-02: Counterexample to Scenario --- *)

let trace_value_of_finding = Trace.value_of_finding

let of_finding (f : Ears.Finding.finding) : scenario option =
  match f.counterexample with
  | None -> None
  | Some ce ->
      let kind_s = Ears.Finding.string_of_kind f.kind in
      let rules_s = if f.rule_ids = [] then "" else " (" ^ String.concat ", " f.rule_ids ^ ")" in
      let name = Printf.sprintf "regression: %s%s" kind_s rules_s in
      let given = List.map (fun (k, v) -> (k, trace_value_of_finding v)) ce.initial in
      let steps =
        List.map
          (fun (st : Ears.Finding.step) ->
            {
              event = st.event;
              params = List.map (fun (k, v) -> (k, trace_value_of_finding v)) st.params;
            })
          ce.steps
      in
      Some { name; given; steps; assertions = [] }

let expected_of_outcome : Ears.Finding.step_outcome -> expected_outcome = function
  | Transitioned _ -> ExpTransitioned
  | Rejected _ -> ExpRejected
  | Ignored _ -> ExpIgnored
  | Unhandled -> ExpUnhandled

let pinning ~name (ce : Ears.Finding.counterexample) =
  match List.rev ce.steps with
  | [] -> None
  | (last : Ears.Finding.step) :: _ ->
      let emits =
        match List.map (fun (c : Ears.Finding.emitted) -> c.command) last.commands with
        | [] -> []
        | names -> [ AssertEmits names ]
      in
      Some
        {
          name;
          given = List.map (fun (k, v) -> (k, trace_value_of_finding v)) ce.initial;
          steps =
            List.map
              (fun (st : Ears.Finding.step) ->
                {
                  event = st.event;
                  params = List.map (fun (k, v) -> (k, trace_value_of_finding v)) st.params;
                })
              ce.steps;
          assertions =
            (AssertOutcome (expected_of_outcome last.outcome) :: emits)
            @ List.map (fun (k, v) -> AssertField (k, trace_value_of_finding v)) last.state;
        }

let same_trace (a : scenario) (b : scenario) = a.given = b.given && a.steps = b.steps

let append_dedup ~path new_scenarios =
  let existing_res =
    if Sys.file_exists path then
      match parse_string (In_channel.with_open_bin path In_channel.input_all) with
      | Ok xs -> Ok xs
      | Error msg -> Error ("cannot parse existing scenario file: " ^ msg)
    else Ok []
  in
  Result.bind existing_res (fun existing ->
      let to_add =
        List.filter (fun sc -> not (List.exists (same_trace sc) existing)) new_scenarios
      in
      if to_add = [] then Ok 0
      else
        try
          let oc = open_out_gen [ Open_creat; Open_append; Open_binary ] 0o644 path in
          Fun.protect
            ~finally:(fun () -> close_out oc)
            (fun () ->
              List.iter
                (fun sc ->
                  output_string oc "\n";
                  output_string oc (to_string sc))
                to_add);
          Ok (List.length to_add)
        with Sys_error msg -> Error msg)
