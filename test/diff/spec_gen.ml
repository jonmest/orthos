(* Deterministic generator of well-typed .orthos specs + curated edge-case specs
   specifically crafted to stress semantic equivalence across TS, Rust, OCaml,
   Trace.eval_step, and Z3 (TRUST-01). *)

(* --- Curated edge-case specs --- *)

(* 1. Simultaneous field updates (swap a and b, read pre-state in both updates
      and command args), overlapping guards (first-match priority), shadowing
      event params, and a field/param named `tag` (escaped as `tag_` in TS). *)
let edge_simultaneous_and_shadowing =
  {|
domain EdgeSwap {
  entity Pair {
    a: Int,
    b: Int,
    tag: String,
    flag: Bool
  }
  states { Init, Swapped, Done }
  initial Init where a == 1 and b == 2 and tag == "start" and not flag
  terminal Done
  events {
    Swap(tag: String, delta: Int),
    Bump(a: Int),
    Finish
  }
  commands {
    Recorded(a: Int, b: Int, tag: String),
    PersistState
  }
}

[SW-01] When Swap(tag: String, delta: Int) occurs,
        if status == Init and delta > 0,
        the system shall transition to Swapped
        and set a = b + delta, b = a - delta, tag = tag, flag = true
        and emit Recorded(a, b, tag), PersistState.

[SW-02] When Swap(tag: String, delta: Int) occurs,
        if status == Init and delta <= 0,
        the system shall reject with "delta must be positive".

[SW-03] When Swap(tag: String, delta: Int) occurs,
        if status == Swapped and delta > 0,
        the system shall stay
        and set a = b, b = a, tag = tag
        and emit Recorded(a, b, tag).

[SW-04] When Swap(tag: String, delta: Int) occurs,
        if status == Swapped,
        the system shall ignore because "non-positive swap ignored in Swapped".

[SW-05] When Bump(a: Int) occurs,
        if status != Done and a > 0,
        the system shall stay
        and set b = b + a, a = a + 1
        and emit Recorded(a, b, tag).

[SW-06] When Finish() occurs,
        if status == Swapped and flag,
        the system shall transition to Done
        and emit PersistState.
|}

(* 2. Collections + negative Int map keys + enum total maps + bounded
      quantifiers + short-circuit map membership before indexing. *)
let edge_collections_and_enums =
  {|
domain EdgeColl {
  enum Lane { Fast, Slow, Backup }
  entity Router {
    weights: Map<Lane, Int>,
    active: Map<Lane, Bool>,
    scores: Map<Int, Int>,
    labels: Set<String>,
    primary: Lane
  }
  states { Ready, Locked }
  initial Ready where all l: Lane (weights[l] == 0 and not active[l])
                  and primary == Lane::Fast
  terminal Locked
  events {
    SetWeight(lane: Lane, w: Int),
    PutScore(k: Int, v: Int),
    CheckScore(k: Int),
    AddLabel(s: String),
    RemoveLabel(s: String),
    Lock
  }
  commands {
    Updated(lane: Lane, w: Int),
    ScoreHit(k: Int, v: Int),
    LabelsOut(labels: Set<String>)
  }
}

[EC-01] Every Router shall have all l: Lane (weights[l] >= 0).

[EC-02] When SetWeight(lane: Lane, w: Int) occurs,
        if status == Ready and w >= 0,
        the system shall stay
        and set weights = put(weights, lane, w), active = put(active, lane, (w > 0))
        and emit Updated(lane, w).

[EC-03] When SetWeight(lane: Lane, w: Int) occurs,
        if status == Ready and w < 0,
        the system shall reject with "negative weight".

[EC-04] When PutScore(k: Int, v: Int) occurs,
        if status == Ready,
        the system shall stay
        and set scores = put(scores, k, v).

[EC-05] When CheckScore(k: Int) occurs,
        if status == Ready and k in scores and scores[k] > 0,
        the system shall stay
        and set scores = put(scores, k, scores[k] - 1)
        and emit ScoreHit(k, scores[k]).

[EC-06] When CheckScore(k: Int) occurs,
        if status == Ready and k in scores and scores[k] <= 0,
        the system shall ignore because "score already depleted".

[EC-07] When CheckScore(k: Int) occurs,
        if status == Ready and not (k in scores),
        the system shall reject with "unknown score key".

[EC-08] When AddLabel(s: String) occurs,
        if status == Ready and s != "" and not (s in labels),
        the system shall stay
        and set labels = add(labels, s)
        and emit LabelsOut(labels).

[EC-09] When AddLabel(s: String) occurs,
        if status == Ready and s in labels,
        the system shall ignore because "duplicate label".

[EC-10] When RemoveLabel(s: String) occurs,
        if status == Ready and s in labels,
        the system shall stay
        and set labels = remove(labels, s)
        and emit LabelsOut(labels).

[EC-11] When Lock() occurs,
        if status == Ready and any l: Lane (active[l]),
        the system shall transition to Locked.
|}

(* 3. Set and Map equality (== / !=), Set<Int>, negative Ints, boolean precedence,
      and string special characters. *)
let edge_collection_equality =
  {|
domain EdgeEq {
  enum Slot { A, B }
  entity Box {
    left: Set<String>,
    right: Set<String>,
    nums: Set<Int>,
    m1: Map<String, Int>,
    m2: Map<String, Int>,
    tm1: Map<Slot, Int>,
    tm2: Map<Slot, Int>
  }
  states { Open, Matched }
  initial Open where all s: Slot (tm1[s] == 0 and tm2[s] == 0)
  events {
    AddLeft(x: String),
    AddRight(x: String),
    AddNum(n: Int),
    RemoveNum(n: Int),
    PutM1(k: String, v: Int),
    PutM2(k: String, v: Int),
    PutTM(slot: Slot, v: Int),
    CheckSets,
    CheckMaps,
    CheckTotalMaps
  }
  commands { Same, Diff }
}

[EQ-01] When AddLeft(x: String) occurs,
        if status == Open,
        the system shall stay
        and set left = add(left, x).

[EQ-02] When AddRight(x: String) occurs,
        if status == Open,
        the system shall stay
        and set right = add(right, x).

[EQ-03] When AddNum(n: Int) occurs,
        if status == Open,
        the system shall stay
        and set nums = add(nums, n).

[EQ-04] When RemoveNum(n: Int) occurs,
        if status == Open,
        the system shall stay
        and set nums = remove(nums, n).

[EQ-05] When PutM1(k: String, v: Int) occurs,
        if status == Open,
        the system shall stay
        and set m1 = put(m1, k, v).

[EQ-06] When PutM2(k: String, v: Int) occurs,
        if status == Open,
        the system shall stay
        and set m2 = put(m2, k, v).

[EQ-07] When PutTM(slot: Slot, v: Int) occurs,
        if status == Open,
        the system shall stay
        and set tm1 = put(tm1, slot, v), tm2 = put(tm2, slot, v).

[EQ-08] When CheckSets() occurs,
        if status == Open and left == right,
        the system shall stay
        and emit Same.

[EQ-09] When CheckSets() occurs,
        if status == Open and left != right,
        the system shall stay
        and emit Diff.

[EQ-10] When CheckMaps() occurs,
        if status == Open and m1 == m2,
        the system shall stay
        and emit Same.

[EQ-11] When CheckMaps() occurs,
        if status == Open and m1 != m2,
        the system shall stay
        and emit Diff.

[EQ-12] When CheckTotalMaps() occurs,
        if status == Open and tm1 == tm2,
        the system shall stay
        and emit Same.

[EQ-13] When CheckTotalMaps() occurs,
        if status == Open and tm1 != tm2,
        the system shall stay
        and emit Diff.
|}

let curated_specs =
  [
    ("edge_simultaneous_and_shadowing", edge_simultaneous_and_shadowing);
    ("edge_collections_and_enums", edge_collections_and_enums);
    ("edge_collection_equality", edge_collection_equality);
  ]

(* --- Deterministic random spec generator --- *)

(* Generates a valid, self-contained .orthos spec from [seed] with:
   - 3..4 states, an optional enum, 3..4 fields (Int, Bool, String, Set, Map)
   - 3..4 events with typed params
   - 2..3 commands (including optional PersistState)
   - 6..10 rules covering transitions, stays, simultaneous updates,
     overlapping first-match guards, rejects, ignores, and unhandled cells. *)
let domain_text ~dom ~use_enum ~use_persist ~init_limit =
  let states = [ "S0"; "S1"; "S2"; "S3" ] in
  let buf = Buffer.create 1024 in
  let add fmt = Printf.bprintf buf fmt in
  add "domain %s {\n" dom;
  if use_enum then add "  enum Mode { Alpha, Beta }\n";
  add "  entity Item {\n";
  add "    count: Int,\n";
  add "    limit: Int,\n";
  add "    ok: Bool,\n";
  add "    label: String,\n";
  add "    seen: Set<String>,\n";
  add "    scores: Map<Int, Int>";
  if use_enum then add ",\n    mode: Mode,\n    per_mode: Map<Mode, Int>\n" else add "\n";
  add "  }\n";
  add "  states { %s }\n" (String.concat ", " states);
  if use_enum then
    add
      "  initial S0 where count == 0 and limit == %d and not ok and label == \"\" and mode == \
       Mode::Alpha and all m: Mode (per_mode[m] == 0)\n"
      init_limit
  else add "  initial S0 where count == 0 and limit == %d and not ok and label == \"\"\n" init_limit;
  add "  terminal S3\n";
  add "  events {\n";
  add "    Inc(delta: Int, name: String),\n";
  add "    Toggle(k: Int),\n";
  if use_enum then add "    SetMode(m: Mode, v: Int),\n";
  add "    Advance,\n";
  add "    Close\n";
  add "  }\n";
  add "  commands {\n";
  add "    Notify(count: Int, label: String),\n";
  add "    Audit(k: Int)";
  if use_persist then add ",\n    PersistState\n" else add "\n";
  add "  }\n";
  add "}\n\n";
  Buffer.contents buf

let rules_text ~seed ~use_enum ~use_persist ~target1 ~min_count =
  let buf = Buffer.create 2048 in
  let add fmt = Printf.bprintf buf fmt in
  let rule_num = ref 0 in
  let next_id () =
    incr rule_num;
    Printf.sprintf "G%d-%02d" seed !rule_num
  in
  (* Invariant *)
  add "[%s] Every Item shall have count >= 0 and limit >= 1.\n\n" (next_id ());
  (* Rule 1: Inc in S0 or S1 when delta > 0 and count + delta <= limit *)
  add "[%s] When Inc(delta: Int, name: String) occurs,\n" (next_id ());
  add
    "        if (status == S0 or status == S1) and delta > 0 and count + delta <= limit and name \
     != \"\",\n";
  add "        the system shall transition to %s\n" target1;
  add
    "        and set count = count + delta, label = name, seen = add(seen, name), scores = \
     put(scores, delta, count)\n";
  add "        and emit Notify(count, name)%s.\n\n" (if use_persist then ", PersistState" else "");
  (* Rule 2: Inc overlapping first-match: if delta > 0 and name == "" *)
  add "[%s] When Inc(delta: Int, name: String) occurs,\n" (next_id ());
  add "        if status != S3 and delta > 0 and name == \"\",\n";
  add "        the system shall reject with \"empty name\".\n\n";
  (* Rule 3: Inc when delta <= 0 *)
  add "[%s] When Inc(delta: Int, name: String) occurs,\n" (next_id ());
  add "        if status != S3 and delta <= 0,\n";
  add "        the system shall ignore because \"non-positive delta\".\n\n";
  (* Rule 4: Toggle with short-circuit map read + simultaneous update *)
  add "[%s] When Toggle(k: Int) occurs,\n" (next_id ());
  add "        if status != S3 and k in scores and scores[k] >= 0,\n";
  add "        the system shall stay\n";
  add "        and set ok = (not ok), scores = put(scores, k, scores[k] + 1)\n";
  add "        and emit Audit(k).\n\n";
  (* Rule 5: Toggle when k not in scores *)
  add "[%s] When Toggle(k: Int) occurs,\n" (next_id ());
  add "        if status != S3 and not (k in scores),\n";
  add "        the system shall stay\n";
  add "        and set ok = (not ok), scores = put(scores, k, count)\n";
  add "        and emit Audit(k).\n\n";
  if use_enum then (
    add "[%s] When SetMode(m: Mode, v: Int) occurs,\n" (next_id ());
    add "        if status != S3 and v >= 0,\n";
    add "        the system shall stay\n";
    add "        and set mode = m, per_mode = put(per_mode, m, v).\n\n";
    add "[%s] When SetMode(m: Mode, v: Int) occurs,\n" (next_id ());
    add "        if status != S3 and v < 0,\n";
    add "        the system shall reject with \"negative mode value\".\n\n");
  (* Rule: Advance S0 -> S1, S1 -> S2 *)
  add "[%s] When Advance() occurs,\n" (next_id ());
  add "        if status == S0 and count >= %d,\n" min_count;
  add "        the system shall transition to S1\n";
  add "        and set ok = true\n";
  add "        and emit Notify(count, label).\n\n";
  add "[%s] When Advance() occurs,\n" (next_id ());
  add "        if status == S1 and ok,\n";
  add "        the system shall transition to S2\n";
  add "        and emit Notify(count, label)%s.\n\n" (if use_persist then ", PersistState" else "");
  add "[%s] When Advance() occurs,\n" (next_id ());
  add "        if status == S2,\n";
  add "        the system shall ignore because \"already in S2\".\n\n";
  (* Rule: Close -> S3 *)
  add "[%s] When Close() occurs,\n" (next_id ());
  add "        if status != S3,\n";
  add "        the system shall transition to S3\n";
  add "        and emit Notify(count, label)%s.\n" (if use_persist then ", PersistState" else "");
  Buffer.contents buf

let generate_random_spec ~seed : string * string =
  let rng = Walk.make_rng seed in
  let pick = Walk.pick rng in
  let next = Walk.next_int rng in
  let dom = Printf.sprintf "GenSpec%d" seed in
  let use_enum = next 2 = 0 in
  let use_persist = next 2 = 0 in
  let init_limit = 5 + next 15 in
  let target1 = pick [ "S0"; "S1" ] in
  let min_count = next 3 in
  ( dom,
    domain_text ~dom ~use_enum ~use_persist ~init_limit
    ^ rules_text ~seed ~use_enum ~use_persist ~target1 ~min_count )
