(* System invariants of two members ([Every a, b in P shall have ...]):
   proved for any number of members on the products with two instances,
   or violated with a path that has two members, on one parent or on two.
   Caps ([count(m in P where ...) <= c]) the same way, on the products with
   c + 1 instances *)

open Ears.Finding

let show fs = String.concat "\n" (List.map format_finding fs)

let directory files =
  let dir = Filename.temp_dir "orthos_pair" "" in
  List.iter
    (fun (name, text) ->
      Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc text))
    files;
  dir

let team =
  {|
domain Team {
  entity Team { size: Int }
  states { Open }
  initial Open where size == 0
  events { Grow }
  commands { }
}

[T-10] When Grow occurs, the system shall stay and set size = size + 1.
|}

let worker =
  {|
domain Worker {
  entity Worker { team: String }
  states { New, Idle, Leading }
  initial New where team == ""
  events { Join(t: String), Promote, StepDown }
  commands { }
}

[W-10] When Join(t) occurs, if status == New, the system shall transition to Idle and set team = t.
[W-11] When Promote occurs, if status == Idle, the system shall transition to Leading.
[W-12] When StepDown occurs, if status == Leading, the system shall transition to Idle.
|}

(* A worker is promoted only while no worker leads *)
let acceptance = " and all w in workers (w.status != Worker::Leading)"

(* [by_team] gives Promote a team param, for guards about one team *)
let crew ?(acceptance = acceptance) ?(by_team = false) invariants =
  let system =
    Printf.sprintf
      {|system Crew

import "./team.orthos" as Team
import "./worker.orthos" as Worker

many teams: Team by String
many workers: Worker by String on teams via team

events {
  MakeTeam(t: String),
  Hire(id: String, t: String),
  Promote(id: String%s),
  StepDown(id: String)
}

[C-10] When MakeTeam(t) occurs, if not (t in teams), the system shall create teams[t].

[C-20] When Hire(id, t) occurs, if t in teams and not (id in workers),
       the system shall create workers[id] on t and step it with Join(t).

[C-30] When Promote(id%s) occurs, if id in workers%s,
       the system shall step workers[id] with Promote.

[C-40] When StepDown(id) occurs, if id in workers, the system shall step workers[id] with StepDown.

%s
|}
      (if by_team then ", t: String" else "")
      (if by_team then ", t" else "")
      acceptance invariants
  in
  let dir =
    directory [ ("team.orthos", team); ("worker.orthos", worker); ("crew.system", system) ]
  in
  Filename.concat dir "crew.system"

let checked path =
  let loaded = System.Load.load path in
  match loaded.loaded with
  | None ->
      Alcotest.failf "the system does not load:\n%s"
        (show (List.map (fun (l : Ears.Report.located) -> l.finding) loaded.findings))
  | Some loaded -> System.Check.check loaded

let lint path =
  match checked path with
  | Some c, findings ->
      Alcotest.(check (list string)) "no error" [] (List.map format_finding (errors findings));
      System.Lint.lint c
  | None, findings -> Alcotest.failf "the system has errors:\n%s" (show findings)

let level_of id (r : System.Lint.result) =
  match List.find_opt (fun (e : evidence) -> subject_name e.subject = id) r.evidence with
  | Some e -> e.level
  | None -> Alcotest.failf "no evidence for %s" id

let violation id (r : System.Lint.result) =
  match
    List.find_opt
      (fun f -> f.kind = SystemInvariantViolation && f.rule_ids = [ id ] && f.severity = Error)
      r.findings
  with
  | Some f -> f
  | None -> Alcotest.failf "expected %s to be violated, got:\n%s" id (show r.findings)

let path_of f =
  match f.counterexample with
  | Some p -> p
  | None -> Alcotest.failf "expected a counterexample:\n%s" (format_finding f)

let outcomes f =
  List.map (fun (s : step) -> s.event ^ " -> " ^ string_of_step_outcome s.outcome) (path_of f).steps

let leaders =
  {|
[C-90] Every a, b in workers shall have
       not (a.status == Worker::Leading and b.status == Worker::Leading).
|}

let test_proved () =
  let r =
    lint
      (crew
         (leaders
        ^ {|
[C-91] Every a, b in workers shall have
       a.team != b.team or not (a.status == Worker::Leading and b.status == Worker::Leading).
|}
         ))
  in
  List.iter
    (fun id ->
      match level_of id r with
      | Proved _ -> ()
      | Bounded _ | Violated -> Alcotest.failf "%s not proved:\n%s" id (show r.findings))
    [ "C-90"; "C-91" ];
  Alcotest.(check (list string))
    "for any number of workers" [ "workers" ] (List.assoc "C-90" r.populations);
  Alcotest.(check (list string)) "no finding" [] (List.map format_finding r.findings)

(* Without the acceptance, two workers lead: the path has both, each named
   by its key in the rules it takes *)
let test_violated_with_two_members () =
  let f = violation "C-90" (lint (crew ~acceptance:"" leaders)) in
  Alcotest.(check bool) "two members" true (Test_util.contains "2 members of workers" f.message);
  let promoted =
    List.filter (fun o -> Test_util.contains "Promote -> C-30 (workers[" o) (outcomes f)
  in
  Alcotest.(check int) "both promoted" 2 (List.length promoted);
  let last = List.rev (path_of f).steps |> List.hd in
  let leading =
    List.filter
      (fun (name, v) -> Test_util.contains ".status" name && v = State "Leading")
      last.state
  in
  Alcotest.(check int) "two leaders in the last state" 2 (List.length leading);
  Alcotest.(check bool)
    "no second-instance name" false
    (List.exists (fun (name, _) -> String.contains name '\'') last.state)

(* Two members may share their parent or not: each layout is checked *)
let test_layouts () =
  let r =
    lint
      (crew
         {|
[C-92] Every a, b in workers shall have a.team != b.team.
[C-93] Every a, b in workers shall have a.team == b.team.
[C-94] Every a, b in workers shall have teams[a.team].size == teams[b.team].size.
|})
  in
  let teams id =
    let f = violation id r in
    Alcotest.(check bool)
      (id ^ ": two workers") true
      (Test_util.contains "2 members of workers" f.message);
    f.message
  in
  Alcotest.(check bool) "one team" true (Test_util.contains "1 member of teams" (teams "C-92"));
  Alcotest.(check bool) "two teams" true (Test_util.contains "2 members of teams" (teams "C-93"));
  Alcotest.(check bool)
    "a team's own step" true
    (List.exists (fun o -> Test_util.contains "Grow -> teams[" o) (outcomes (violation "C-94" r)))

(* "At most one leader per team": the guard reads the event's team in the
   acceptance, and the candidate's team in the selection *)
let test_sibling_guard () =
  let per_team =
    {|
[C-91] Every a, b in workers shall have
       a.team != b.team or not (a.status == Worker::Leading and b.status == Worker::Leading).
|}
  in
  let guard = " and all w in workers (w.team != t or w.status != Worker::Leading)" in
  let r = lint (crew ~by_team:true ~acceptance:(" and workers[id].team == t" ^ guard) per_team) in
  (match level_of "C-91" r with
  | Proved _ -> ()
  | Bounded _ | Violated -> Alcotest.failf "C-91 not proved:\n%s" (show r.findings));
  (* Without the candidate's team, a leader of another team is promoted *)
  let f = violation "C-91" (lint (crew ~by_team:true ~acceptance:guard per_team)) in
  Alcotest.(check bool) "one team" true (Test_util.contains "1 member of teams" f.message)

let test_check_errors () =
  let errors_of invariants =
    match checked (crew invariants) with
    | Some _, _ -> Alcotest.failf "expected errors for %s" invariants
    | None, findings -> List.map (fun f -> f.message) (errors findings)
  in
  let expect ~sub invariants =
    let messages = errors_of invariants in
    if not (List.exists (Test_util.contains sub) messages) then
      Alcotest.failf "expected %S, got:\n%s" sub (String.concat "\n" messages)
  in
  expect ~sub:"names one member twice" "[C-95] Every a, a in workers shall have a.team != \"\".";
  expect ~sub:"has the name of a component"
    "[C-95] Every a, teams in workers shall have a.team != \"\".";
  expect ~sub:"has no field" "[C-95] Every a, b in workers shall have b.size == 0.";
  expect ~sub:"Every m, n in P"
    "[C-95] Every a in workers shall have all b in workers (a.team == b.team)."

(* --- Caps --- *)

let is_proved_level id r =
  match level_of id r with
  | Proved _ -> ()
  | Bounded _ | Violated -> Alcotest.failf "%s not proved:\n%s" id (show r.findings)

let test_caps_proved () =
  let r =
    lint
      (crew
         {|
[C-80] The system shall have count(w in workers where w.status == Worker::Leading) <= 1.
[C-81] Every t in teams shall have count(w in workers on t where w.status == Worker::Leading) < 2.
[C-82] The system shall have count(w in workers where w.status == Worker::New) == 0.
|})
  in
  List.iter (fun id -> is_proved_level id r) [ "C-80"; "C-81"; "C-82" ];
  Alcotest.(check (list string))
    "for any number of workers" [ "workers" ] (List.assoc "C-80" r.populations);
  Alcotest.(check (list string)) "no finding" [] (List.map format_finding r.findings)

(* Without the acceptance, three workers lead: in one team, for a cap per
   team; anywhere, for a cap of the whole crew *)
let test_caps_violated () =
  let r =
    lint
      (crew ~acceptance:""
         {|
[C-83] The system shall have count(w in workers where w.status == Worker::Leading) <= 2.
[C-84] Every t in teams shall have count(w in workers on t where w.status == Worker::Leading) <= 2.
|})
  in
  let f = violation "C-83" r in
  Alcotest.(check bool) "three workers" true (Test_util.contains "3 members of workers" f.message);
  let last = List.rev (path_of f).steps |> List.hd in
  Alcotest.(check int)
    "three leaders in the last state" 3
    (List.length
       (List.filter
          (fun (name, v) -> Test_util.contains ".status" name && v = State "Leading")
          last.state));
  let f = violation "C-84" r in
  Alcotest.(check bool) "in one team" true (Test_util.contains "1 member of teams" f.message);
  Alcotest.(check bool) "three workers" true (Test_util.contains "3 members of workers" f.message)

(* Ways the chains of k members meet: one parent level gives the set
   partitions of k (Bell numbers), a cap per parent one *)
let test_cap_layouts () =
  match checked (crew "") with
  | Some c, _ ->
      let count members per_parent =
        List.length (System.Cap.layouts c.product ~pop:"workers" ~members ~per_parent)
      in
      Alcotest.(check (list int))
        "layouts" [ 1; 2; 5; 15; 1 ]
        [ count 1 false; count 2 false; count 3 false; count 4 false; count 4 true ]
  | None, findings -> Alcotest.failf "the crew has errors:\n%s" (show findings)

let test_cap_errors () =
  let errors_of ?(rules = "") invariants =
    match checked (crew (rules ^ invariants)) with
    | Some _, _ -> Alcotest.failf "expected errors for %s" invariants
    | None, findings -> List.map (fun f -> f.message) (errors findings)
  in
  let expect ~sub ?rules invariants =
    let messages = errors_of ?rules invariants in
    if not (List.exists (Test_util.contains sub) messages) then
      Alcotest.failf "expected %S, got:\n%s" sub (String.concat "\n" messages)
  in
  let leading = "where w.status == Worker::Leading" in
  expect ~sub:"which only an invariant reads"
    ~rules:
      (Printf.sprintf
         "[C-50] When StepDown(id) occurs, if count(w in workers %s) <= 1, the system shall reject \
          with \"keep a leader\".\n"
         leading)
    "";
  expect ~sub:"is an aggregate"
    (Printf.sprintf
       "[C-85] The system shall have count(w in workers where count(v in workers %s) > 0) <= 1."
       leading);
  expect ~sub:"S7"
    "[C-85] The system shall have count(w in workers where teams[w.team].size > 0) <= 5.";
  expect ~sub:"never holds"
    (Printf.sprintf "[C-85] The system shall have count(w in workers %s) < 0." leading);
  expect ~sub:"counts or sums members" "[C-85] The system shall have 1 == 1.";
  expect ~sub:"does not depend on t"
    (Printf.sprintf "[C-85] Every t in teams shall have count(w in workers %s) <= 1." leading);
  expect ~sub:"name it in the head"
    (Printf.sprintf "[C-85] The system shall have count(w in workers on t %s) <= 1." leading);
  expect ~sub:"the parent population of workers is teams"
    (Printf.sprintf "[C-85] Every v in workers shall have count(w in workers on v %s) <= 1." leading);
  expect ~sub:"S3"
    "[C-85] The system shall have count(w in workers where all v in workers (v.team == w.team)) <= \
     1."

let () =
  Alcotest.run "system pairs"
    [
      ( "two members",
        [
          Alcotest.test_case "proved for any number of members" `Quick test_proved;
          Alcotest.test_case "violated with two members" `Quick test_violated_with_two_members;
          Alcotest.test_case "shared and separate parents" `Quick test_layouts;
          Alcotest.test_case "a sibling guard per parent" `Quick test_sibling_guard;
          Alcotest.test_case "check errors" `Quick test_check_errors;
        ] );
      ( "caps",
        [
          Alcotest.test_case "proved for any number of members" `Quick test_caps_proved;
          Alcotest.test_case "violated with c + 1 members" `Quick test_caps_violated;
          Alcotest.test_case "layouts" `Quick test_cap_layouts;
          Alcotest.test_case "check errors" `Quick test_cap_errors;
        ] );
    ]
