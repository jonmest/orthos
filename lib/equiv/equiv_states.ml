open Ears.Ast
module F = Ears.Finding
module Emap = Ears.Equiv_map
module S = Smt.Symbolic
open Equiv_issue
open Equiv_env

let describe_parts failing = String.concat ", " (List.map fst failing)

(* The line of the first failing part the spec declares: an invariant, or
   the initial declaration *)
let part_line (spec : spec) labels =
  List.find_map
    (fun label ->
      if label = "the initial declaration" then Some spec.initial.init_line else line_of spec label)
    labels

(* [m] takes every state [accepted_o] admits to one [accepted_n] admits,
   and [r] every state [accepted_n] admits to one [accepted_o] admits that
   [m] takes back; [what] names the function, [kind] the finding. Each
   failing part is reported once: after a witness, the parts it broke are
   assumed, for this clause and the next ones. *)
let same_accepted env ~what ~kind ~accepted_o ~accepted_n =
  let at_most = 8 in
  let ids_in (spec : spec) labels = List.filter (fun l -> Option.is_some (line_of spec l)) labels in
  let rec forward (c : compiled) assumed rounds =
    let x = fresh env env.o "x" in
    let parts_n = accepted_n env.n (c.image x) in
    let parts = List.filter (fun (label, _) -> not (List.mem label assumed)) parts_n in
    if rounds >= at_most || parts = [] then assumed
    else
      match
        check env ~shown:(shown_terms env.o x)
          ([ all_of env (accepted_o env.o x); c.applies x; neg env (all_of env parts) ]
          @ List.filter_map
              (fun (label, z) -> if List.mem label assumed then Some z else None)
              parts_n)
      with
      | Unsat -> assumed
      | Gave_up reason ->
          gave_up env (Printf.sprintf "what the new %s accepts (%s)" what c.clause.id) reason;
          assumed
      | Sat model ->
          let failing = List.filter (fun (_, z) -> not (holds model z)) parts in
          let witness = state_witness env.o model x in
          let labels = List.map fst failing in
          let image =
            if c.clause.source = c.clause.target && c.clause.implicit then "the same state"
            else Printf.sprintf "its image in %s (by %s)" c.clause.target c.clause.id
          in
          add env
            (issue ~side:New ?line:(part_line env.n_written labels) ~witness
               ?state:(status_of witness) kind (ids_in env.n_written labels)
               "the old %s accepts the state in the witness, but the new one refuses %s: it breaks \
                %s"
               what image (describe_parts failing));
          forward c (assumed @ labels) (rounds + 1)
  in
  let rec reverse (c : compiled) assumed rounds =
    let y = fresh env env.n "y" in
    let x = c.image y in
    let parts_o = accepted_o env.o x in
    let back = ("map:" ^ c.clause.id, maps env x y) in
    let goal = List.filter (fun (label, _) -> not (List.mem label assumed)) (parts_o @ [ back ]) in
    if rounds >= at_most || goal = [] then assumed
    else
      match
        check env ~shown:(shown_terms env.n y)
          ([ all_of env (accepted_n env.n y); c.applies y; neg env (all_of env goal) ]
          @ List.filter_map
              (fun (label, z) -> if List.mem label assumed then Some z else None)
              (parts_o @ [ back ]))
      with
      | Unsat -> assumed
      | Gave_up reason ->
          gave_up env (Printf.sprintf "what the old %s accepts (%s)" what c.clause.id) reason;
          assumed
      | Sat model -> (
          let failing = List.filter (fun (_, z) -> not (holds model z)) parts_o in
          let witness = state_witness env.n model y in
          match failing with
          | _ :: _ ->
              let labels = List.map fst failing in
              let image =
                if c.clause.source = c.clause.target && c.clause.implicit then "the same state"
                else
                  Printf.sprintf "the state it stands for in %s (by %s)" c.clause.target c.clause.id
              in
              add env
                (issue ~side:Old ?line:(part_line env.o_written labels) ~witness
                   ?state:(status_of witness) kind (ids_in env.o_written labels)
                   "the new %s accepts the state in the witness, but the old one refuses %s: it \
                    breaks %s"
                   what image (describe_parts failing));
              reverse c (assumed @ labels) (rounds + 1)
          | [] ->
              add env
                (issue
                   ~side:(if Option.is_some c.clause.line then Map_file else New)
                   ?line:c.clause.line ~witness ?state:(status_of witness) F.EquivMapInvalid
                   [ c.clause.id ]
                   "the reverse clause %s takes the new state in the witness to an old state that \
                    the map does not take back to it: fix the reverse clause or the clauses of %s"
                   c.clause.id c.clause.target);
              reverse c (assumed @ [ fst back ]) (rounds + 1))
  in
  ignore (List.fold_left (fun assumed c -> forward c assumed 0) [] env.forward);
  ignore (List.fold_left (fun assumed c -> reverse c assumed 0) [] env.reverse)

(* [m] is defined on every state the old core can hold, [r] on every state
   the new [restore] accepts *)
let totality env =
  let x = fresh env env.o "x" in
  (match
     check env ~shown:(shown_terms env.o x) (basis env x @ [ neg env (covered env env.forward x) ])
   with
  | Unsat -> ()
  | Gave_up reason -> gave_up env "that the map covers every state" reason
  | Sat model ->
      let witness = state_witness env.o model x in
      add env
        (issue ~side:Old ~witness ?state:(status_of witness) F.EquivMapInvalid []
           "no clause of the map applies to the old state in the witness, which the old core can \
            hold: widen the guards of the clauses of %s"
           (Option.value (status_of witness) ~default:"its state")));
  let y = fresh env env.n "y" in
  match
    check env ~shown:(shown_terms env.n y)
      [ all_of env (restorable env.n y); neg env (covered env env.reverse y) ]
  with
  | Unsat -> ()
  | Gave_up reason -> gave_up env "that the reverse map covers every restorable state" reason
  | Sat model ->
      let witness = state_witness env.n model y in
      add env
        (issue ~side:New ~witness ?state:(status_of witness) F.EquivMapInvalid []
           "no reverse clause applies to the new state in the witness, which the new `restore` \
            accepts: widen the guards of the reverse clauses of %s"
           (Option.value (status_of witness) ~default:"its state"))
