type budget = { deadline : float }

let budget ms = { deadline = Unix.gettimeofday () +. (float_of_int ms /. 1000.) }
let left b = max 0 (int_of_float ((b.deadline -. Unix.gettimeofday ()) *. 1000.))

type 'w verdict =
  | Proved of { certificate : Chc.certificate; by : Ears.Finding.proof_method }
  | Violated of { path : Ears.Finding.counterexample; reading : 'w; deeper : bool }
  | Bounded of string

let target id = function
  | Chc.Bad_state holds -> Bmc.At_state (id, holds)
  | Chc.Bad_step holds -> Bmc.At_step (id, holds)

let bound depth =
  if depth > 0 then Printf.sprintf "model-checked to depth %d" depth else "not model-checked"

let level ~depth = function
  | Proved { by; _ } -> Ears.Finding.Proved by
  | Violated _ -> Ears.Finding.Violated
  | Bounded _ -> Ears.Finding.Bounded depth

let reached = function
  | Bmc.Reached path | Bmc.Reached_reordered { path; _ } -> Some path
  | Bmc.Unreached | Bmc.Gave_up _ -> None

(* A path of [n] steps Spacer found, replayed by bounded model checking,
   which finds the shortest one; a bad step is the step after the path *)
let replay ts ~read id bad n =
  let depth = match bad with Chc.Bad_state _ -> n | Chc.Bad_step _ -> n + 1 in
  match Bmc.search_reading ts ~depth ~read [ target id bad ] with
  | [ (_, outcome, Some reading) ] -> (
      match reached outcome with
      | Some path -> Violated { path; reading; deeper = true }
      | None ->
          Bounded
            (Printf.sprintf "Spacer found a path of %s, which bounded model checking did not replay"
               (Triage.steps n)))
  | [ (_, Bmc.Gave_up reason, None) ] ->
      Bounded
        (Printf.sprintf "Spacer found a path of %s, but bounded model checking gave up on it: %s"
           (Triage.steps n) reason)
  | _ ->
      Bounded
        (Printf.sprintf "Spacer found a path of %s, which bounded model checking did not replay"
           (Triage.steps n))

let settle ts ~depth ~timeout_ms ~budget ?(known = []) ?proofs ?(candidates = []) ~read properties =
  let proofs = Option.value proofs ~default:ts in
  let searched =
    if depth > 0 then
      List.map
        (fun (_, outcome, reading) -> (outcome, reading))
        (Bmc.search_reading ts ~depth ~read (List.map (fun (id, bad) -> target id bad) properties))
    else List.map (fun _ -> (Bmc.Unreached, None)) properties
  in
  let known = ref known in
  (* The candidates' inductive subset, worked out once, when Spacer first
     leaves a property unsettled, within that property's time *)
  let strengthened = ref None in
  let strengthen () =
    match !strengthened with
    | Some certs -> certs
    | None ->
        let certs =
          Option.to_list
            (Houdini.certificate proofs ~timeout_ms:(min timeout_ms (left budget)) candidates)
        in
        strengthened := Some certs;
        certs
  in
  (* When Spacer cannot settle a property, the inductive candidates and
     the known certificates may still rule it out *)
  let fallback bad =
    if candidates = [] || left budget <= 0 then None
    else
      Chc.by_lemmas proofs
        ~timeout_ms:(min timeout_ms (max 1 (left budget)))
        (!known @ strengthen ())
        bad
  in
  List.map2
    (fun (id, bad) (outcome, reading) ->
      match (reached outcome, reading) with
      | Some path, Some reading -> (id, Violated { path; reading; deeper = false })
      | Some _, None | None, _ ->
          let unproved reason =
            match outcome with
            | Bmc.Gave_up why ->
                Bounded (Printf.sprintf "%s; bounded model checking gave up: %s" reason why)
            | Bmc.Reached _ | Bmc.Reached_reordered _ | Bmc.Unreached -> Bounded reason
          in
          let verdict =
            if timeout_ms <= 0 then unproved "unbounded proofs are off"
            else if left budget <= 0 then
              unproved "the proof budget ran out (raise it with --proof-budget)"
            else
              match
                Chc.prove proofs ~timeout_ms:(min timeout_ms (left budget)) ~known:!known bad
              with
              | Proved cert ->
                  known := !known @ [ cert ];
                  Proved { certificate = cert; by = Spacer }
              | Unknown reason -> (
                  match fallback bad with
                  | Some cert ->
                      known := !known @ [ cert ];
                      Proved { certificate = cert; by = Strengthened }
                  | None -> unproved ("Spacer could not settle it: " ^ reason))
              | Reachable n -> replay ts ~read id bad n
          in
          (id, verdict))
    properties searched
