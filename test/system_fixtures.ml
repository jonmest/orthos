(* Shared by the system tests: a small system (one hub, groups, and items
   in groups), a copy of the refunds example, and helpers to check and lint them *)

open Ears.Finding

let show fs = String.concat "\n" (List.map format_finding fs)

(* A directory holding the files, by name *)
let directory files =
  let dir = Filename.temp_dir "orthos_system" "" in
  List.iter
    (fun (name, text) ->
      Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc text))
    files;
  dir

let read path = In_channel.with_open_bin path In_channel.input_all

(* --- A small system: one hub, groups, and items in groups --- *)

let hub =
  {|
domain Hub {
  entity Hub { level: Int }
  states { Open, Closed }
  initial Open where level == 0
  events { Raise, Close, Reopen }
  commands { }
}

[H-01] Every Hub shall have level >= 0.
[H-10] When Raise occurs, the system shall stay and set level = level + 1.
[H-11] When Close occurs, if status == Open, the system shall transition to Closed.
[H-12] When Close occurs, if status == Closed, the system shall reject with "already closed".
[H-13] When Reopen occurs, if status == Closed, the system shall transition to Open.
[H-14] When Reopen occurs, if status == Open, the system shall reject with "already open".
|}

let group =
  {|
domain Group {
  entity Group { size: Int }
  states { Active, Frozen { frozen_level: Int } }
  initial Active where size == 0
  events { Freeze(l: Int), Thaw, Grow }
  commands { }
}

[G-01] Every Group shall have size >= 0.
[G-10] When Freeze(l) occurs, if status == Active, the system shall transition to Frozen and set frozen_level = l.
[G-11] When Freeze(l) occurs, if status == Frozen, the system shall reject with "already frozen".
[G-12] When Thaw occurs, if status == Frozen, the system shall transition to Active.
[G-13] When Grow occurs, the system shall stay and set size = size + 1.
|}

(* [join] is the rule that sets the parent link; [initial] is the initial
   predicate, which leaves [closed] to the creation (S-20 and S-21 give it) *)
let item ?(join = "if status == New, the system shall transition to Live and set group = g")
    ?(initial = {|group == "" and seen == 0|}) () =
  Printf.sprintf
    {|
domain Item {
  entity Item { group: String, seen: Int, closed: Bool }
  states { New, Live }
  initial New where %s
  events { Join(g: String), Seen(l: Int), HubClosed, HubOpened }
  commands { }
}

[I-10] When Join(g) occurs, %s.
[I-11] When Seen(l) occurs, if status == Live, the system shall stay and set seen = l.
[I-12] When HubClosed occurs, the system shall stay and set closed = true.
[I-13] When HubOpened occurs, the system shall stay and set closed = false.
|}
    initial join

let header =
  {|system Shop

import "./hub.orthos" as Hub
import "./group.orthos" as Group
import "./item.orthos" as Item

one  hub:    Hub
many groups: Group by String
many items:  Item by String on groups via group

events {
  MakeGroup(g: String),
  AddItem(id: String, g: String),
  Close,
  Reopen,
  Freeze(g: String)
}
|}

(* Rules that keep every item's [closed] equal to the hub's state *)
let rules =
  {|
[S-10] When MakeGroup(g) occurs, the system shall create groups[g].

[S-20] When AddItem(id, g) occurs,
       if g in groups and hub.status == Hub::Open,
       the system shall create items[id] on g with closed = false and step it with Join(g).

[S-21] When AddItem(id, g) occurs,
       if g in groups and hub.status == Hub::Closed,
       the system shall create items[id] on g with closed = true and step it with Join(g).

[S-30] When Close occurs,
       the system shall step hub with Close and step every i in items with HubClosed.

[S-31] When Reopen occurs,
       the system shall step hub with Reopen and step every i in items with HubOpened.

[S-40] When Freeze(g) occurs,
       if g in groups,
       the system shall step groups[g] with Freeze(hub.level)
       and step every i in items on g with Seen(hub.level).
|}

let invariants =
  {|
[S-90] Every i in items shall have i.closed == (hub.status == Hub::Closed).
[S-91] Every i in items shall have i.seen <= hub.level.
|}

let shop ?(item = item ()) ?(rules = rules) ?(invariants = invariants) () =
  let dir =
    directory
      [
        ("hub.orthos", hub);
        ("group.orthos", group);
        ("item.orthos", item);
        ("shop.system", header ^ rules ^ invariants);
      ]
  in
  Filename.concat dir "shop.system"

let checked path =
  let loaded = System.Load.load path in
  match loaded.loaded with
  | None ->
      Alcotest.failf "the system does not load:\n%s"
        (show (List.map (fun (l : Ears.Report.located) -> l.finding) loaded.findings))
  | Some loaded -> System.Check.check loaded

(* The findings of the type and shape checks *)
let check_findings path = snd (checked path)

let lint path =
  match checked path with
  | Some c, findings -> (findings, System.Lint.lint c)
  | None, findings -> Alcotest.failf "the system has errors:\n%s" (show findings)

let shape_errors fs = List.filter (fun f -> f.kind = SystemShape) fs

let expect_shape ~condition fs =
  match shape_errors fs with
  | [] -> Alcotest.failf "expected a %s system-shape finding, got:\n%s" condition (show fs)
  | found ->
      if not (List.exists (fun f -> Test_util.contains condition f.message) found) then
        Alcotest.failf "expected a %s system-shape finding, got:\n%s" condition (show found)

let expect_clean fs =
  match errors fs with
  | [] -> ()
  | errs -> Alcotest.failf "expected no errors, got:\n%s" (show errs)

let level_of id (r : System.Lint.result) =
  match List.find_opt (fun (e : evidence) -> subject_name e.subject = id) r.evidence with
  | Some e -> e.level
  | None -> Alcotest.failf "no evidence for %s" id

let is_proved = function Proved _ -> true | Bounded _ | Violated -> false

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
  | Some p ->
      List.map (fun (s : step) -> s.event ^ " -> " ^ string_of_step_outcome s.outcome) p.steps
  | None -> Alcotest.failf "expected a counterexample:\n%s" (format_finding f)

let refunds_dir = "../examples/refunds"

(* A copy of the refunds system's specs, with [edit] applied to each file *)
let refunds ?(edit = fun _ text -> text) () =
  let files = [ "payment.orthos"; "refund.orthos"; "refunds.system" ] in
  let dir =
    directory (List.map (fun f -> (f, edit f (read (Filename.concat refunds_dir f)))) files)
  in
  Filename.concat dir "refunds.system"

let replace ~sub ~by text =
  let i = Test_util.index_of sub text in
  String.sub text 0 i ^ by
  ^ String.sub text (i + String.length sub) (String.length text - i - String.length sub)

(* PS-20 without its check of what is left of the capture *)
let drop_capture_check =
  replace ~sub:"\n        and amount <= payments[p].captured - payments[p].refunded,\n" ~by:",\n"

(* A payment that takes a refund past its capture: with the system's check
   dropped too, a refund breaks PS-92 *)
let refund_past_capture text =
  text
  |> replace ~sub:"refunded >= 0 and refunded <= captured." ~by:"refunded >= 0."
  |> replace ~sub:"amount > 0 and refunded + amount <= captured and" ~by:"amount > 0 and"
  |> replace ~sub:"amount <= 0 or refunded + amount > captured or" ~by:"amount <= 0 or"

(* --- A migration of the shop's item --- *)

(* Version 2 of the shop's item: Live is renamed Active, and an item has a
   note *)
let item_v2 =
  {|
domain Item {
  version 2
  entity Item { group: String, seen: Int, closed: Bool, note: String }
  states { New, Active }
  initial New where group == "" and seen == 0 and note == ""
  events { Join(g: String), Seen(l: Int), HubClosed, HubOpened }
  commands { }
}

[I-10] When Join(g) occurs, if status == New, the system shall transition to Active and set group = g.
[I-11] When Seen(l) occurs, if status == Active, the system shall stay and set seen = l.
[I-12] When HubClosed occurs, the system shall stay and set closed = true.
[I-13] When HubOpened occurs, the system shall stay and set closed = false.
|}

let migration_header = {|migration Item from "versions/item@1.orthos" to "item.orthos"
|}

(* Live items become Active; every item gets an empty note *)
let carried = migration_header ^ {|
[MIG-01] Live -> Active.
[MIG-02] set note = "".
|}

(* The same, but every item is migrated as open, whatever the hub *)
let reopened = carried ^ {|[MIG-03] set closed = false.
|}

(* The shop with item v1 frozen by [orthos version freeze], item v2 in its
   place, and the migration: the system file and the migration file *)
let frozen_shop ?invariants migration =
  let path = shop ?invariants () in
  let dir = Filename.dirname path in
  let item_file = Filename.concat dir "item.orthos" in
  let code, _, err = Test_util.run [ "version"; "freeze"; item_file ] in
  if code <> 0 then Alcotest.failf "freeze: %s" err;
  Out_channel.with_open_bin item_file (fun oc -> output_string oc item_v2);
  let migration_file = Filename.concat dir "item.migrate" in
  Out_channel.with_open_bin migration_file (fun oc -> output_string oc migration);
  (path, migration_file)
