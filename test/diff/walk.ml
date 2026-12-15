(* Deterministic state-aware random walk generator and walk minimizer
   for differential testing (TRUST-01). *)

open Ears.Ast
module Trace = Traces.Trace

(* --- Deterministic PRNG (SplitMix64-inspired, 63-bit OCaml int safe) --- *)

type rng = { mutable state : int64 }

let make_rng seed = { state = Int64.logxor (Int64.of_int seed) 0x5a5a5a5a5a5aL }

let next_int rng bound =
  if bound <= 0 then invalid_arg "Walk.next_int: non-positive bound";
  rng.state <- Int64.add (Int64.mul rng.state 6364136223846793005L) 1442695040888963407L;
  let v = Int64.to_int (Int64.shift_right_logical rng.state 16) land max_int in
  v mod bound

let pick rng xs =
  match xs with
  | [] -> invalid_arg "Walk.pick: empty list"
  | _ -> List.nth xs (next_int rng (List.length xs))

let dedup xs =
  let rec go seen acc = function
    | [] -> List.rev acc
    | x :: rest -> if List.mem x seen then go seen acc rest else go (x :: seen) (x :: acc) rest
  in
  go [] [] xs

(* --- Literal extraction from AST --- *)

type pools = { ints : int list; strings : string list }

let extract_expr_lits (ints, strs) e =
  let i_ref = ref ints in
  let s_ref = ref strs in
  let _ =
    map_expr
      (fun node ->
        (match node with
        | IntLit n -> i_ref := n :: (n - 1) :: (n + 1) :: !i_ref
        | StringLit s -> s_ref := s :: !s_ref
        | _ -> ());
        node)
      e
  in
  (!i_ref, !s_ref)

let extract_spec_pools (spec : spec) : pools =
  let ints = ref [ -1; 0; 1; 2; 7; 10; 100 ] in
  let strs = ref [ ""; "a"; "b"; "x"; "k1"; "k2" ] in
  let visit e =
    let i, s = extract_expr_lits (!ints, !strs) e in
    ints := i;
    strs := s
  in
  Option.iter visit spec.initial.init_where;
  List.iter
    (fun (r : rule) ->
      match r.kind with
      | Ubiquitous { predicate; _ } | StateDriven { predicate; _ } -> visit predicate
      | StateForbidEmit _ | Temporal _ -> ()
      | EventDriven { guard; outcome; _ } -> (
          Option.iter visit guard;
          match outcome with
          | Transition { updates; commands; _ } ->
              List.iter (fun (_, e) -> visit e) updates;
              List.iter (fun c -> List.iter visit c.cmd_args) commands
          | Reject _ | Ignore _ -> ()))
    spec.rules;
  { ints = dedup !ints; strings = dedup !strs }

let augment_pools_from_state (pools : pools) (st : Oracle.state_vals) : pools =
  let ints = ref pools.ints in
  let strs = ref pools.strings in
  let rec visit = function
    | Trace.VInt n -> ints := n :: (n - 1) :: (n + 1) :: !ints
    | Trace.VString s -> strs := s :: !strs
    | Trace.VSet xs -> List.iter visit xs
    | Trace.VMap kvs ->
        List.iter
          (fun (k, v) ->
            visit k;
            visit v)
          kvs
    | Trace.VBool _ | Trace.VState _ | Trace.VEnum _ -> ()
  in
  List.iter (fun (_, v) -> visit v) st;
  { ints = dedup !ints; strings = dedup !strs }

(* --- Value and walk generation --- *)

let rec gen_value ~imported_specs (spec : spec) rng (pools : pools) ty : Trace.value =
  match ty with
  (* A value of a range type is clamped into its range *)
  | TNamed n -> (
      match (gen_value ~imported_specs spec rng pools n.named_base, n.named_range) with
      | Trace.VInt i, Some { lo; hi } ->
          let i = match lo with Some l -> max l i | None -> i in
          Trace.VInt (match hi with Some h -> min h i | None -> i)
      | v, (Some _ | None) -> v)
  | TInt ->
      if next_int rng 5 = 0 then Trace.VInt (next_int rng 201 - 100)
      else Trace.VInt (pick rng pools.ints)
  | TBool -> Trace.VBool (next_int rng 2 = 0)
  | TString -> Trace.VString (pick rng pools.strings)
  | TState _ -> Trace.VState (pick rng spec.states)
  | TRef alias -> (
      match List.assoc_opt alias imported_specs with
      | Some sub -> Trace.VState (pick rng sub.states)
      | None -> Trace.VState "Idle")
  | TEnum e -> Trace.VEnum (pick rng (enum_values spec e))
  | TSet et ->
      let n = next_int rng 3 in
      let elems = List.init n (fun _ -> gen_value ~imported_specs spec rng pools et) in
      Trace.canonical (Trace.VSet elems)
  | TMap (TEnum e, vt) ->
      let kvs =
        List.map
          (fun ev -> (Trace.VEnum ev, gen_value ~imported_specs spec rng pools vt))
          (enum_values spec e)
      in
      Trace.canonical (Trace.VMap kvs)
  | TMap (kt, vt) ->
      let n = next_int rng 3 in
      let kvs =
        List.init n (fun _ ->
            ( gen_value ~imported_specs spec rng pools kt,
              gen_value ~imported_specs spec rng pools vt ))
      in
      Trace.canonical (Trace.VMap kvs)

let handled_events (spec : spec) : signature list =
  let names =
    List.fold_left
      (fun acc (r : rule) ->
        match r.kind with
        | EventDriven { event; _ } when not (List.mem event acc) -> acc @ [ event ]
        | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> acc)
      [] spec.rules
  in
  List.filter_map (fun name -> find_signature name spec.events) names

(* Events that have at least one rule whose guard can hold in [cur_status] *)
let relevant_events (spec : spec) (handled : signature list) (cur_status : string) : signature list
    =
  let relevant_names =
    List.filter_map
      (fun (r : rule) ->
        match r.kind with
        | EventDriven { event; guard; _ } ->
            if List.mem cur_status (guard_states spec guard) then Some event else None
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
      spec.rules
  in
  let filtered = List.filter (fun s -> List.mem s.sig_name relevant_names) handled in
  if filtered = [] then handled else filtered

let generate_walk ?(imported_specs = []) (spec : spec) ~seed ~length ~(initial : Oracle.state_vals)
    : Oracle.event_input list =
  let spec = Ears.Elaborate.spec spec in
  let handled = handled_events spec in
  if handled = [] || length <= 0 then []
  else
    let rng = make_rng seed in
    let base_pools = extract_spec_pools spec in
    let rec loop n cur_state acc =
      if n <= 0 then List.rev acc
      else
        let pools = augment_pools_from_state base_pools cur_state in
        let cur_status =
          match List.assoc_opt state_field cur_state with Some (Trace.VState s) -> s | _ -> ""
        in
        let candidates =
          if next_int rng 3 = 0 then handled else relevant_events spec handled cur_status
        in
        let ev_sig = pick rng candidates in
        let ev_params =
          List.map
            (fun (pname, pty) -> (pname, gen_value ~imported_specs spec rng pools pty))
            ev_sig.sig_params
        in
        let ev = { Oracle.ev_name = ev_sig.sig_name; ev_params } in
        let next_state =
          match Trace.eval_step spec ~state:cur_state ~event:ev.ev_name ~params:ev.ev_params with
          | Ok (Trace.StepTransitioned { state; _ })
          | Ok (Trace.StepRejected { state; _ })
          | Ok (Trace.StepIgnored { state; _ })
          | Ok (Trace.StepUnhandled { state }) ->
              state
          | Error _ -> cur_state
        in
        loop (n - 1) next_state (ev :: acc)
    in
    loop length initial []

(* --- Walk minimizer --- *)

let take n xs =
  let rec go acc i = function
    | _ when i <= 0 -> List.rev acc
    | [] -> List.rev acc
    | x :: rest -> go (x :: acc) (i - 1) rest
  in
  go [] n xs

let remove_at idx xs =
  let rec go i acc = function
    | [] -> List.rev acc
    | x :: rest -> if i = idx then List.rev_append acc rest else go (i + 1) (x :: acc) rest
  in
  go 0 [] xs

(* Minimizes a failing event sequence:
   1. Binary search for the shortest failing prefix.
   2. Greedily remove unnecessary earlier events while preserving failure. *)
let minimize ~(still_fails : Oracle.event_input list -> bool) (events : Oracle.event_input list) :
    Oracle.event_input list =
  let n = List.length events in
  if n <= 1 then events
  else
    (* Phase 1: binary search for shortest failing prefix *)
    let rec bsearch lo hi =
      if lo >= hi then lo
      else
        let mid = lo + ((hi - lo) / 2) in
        if still_fails (take mid events) then bsearch lo mid else bsearch (mid + 1) hi
    in
    let prefix_len = bsearch 1 n in
    let best = ref (take prefix_len events) in
    (* Phase 2: try dropping each event from index 0 up to len-2 *)
    let rec shrink idx =
      let len = List.length !best in
      if idx >= len - 1 then !best
      else
        let candidate = remove_at idx !best in
        if still_fails candidate then (
          best := candidate;
          shrink idx)
        else shrink (idx + 1)
    in
    shrink 0
