open Ears.Ast
open Facts

type observation = { status : string; ints : (string * int) list; bools : (string * bool) list }

let rec pairs = function [] -> [] | x :: rest -> List.map (fun y -> (x, y)) rest @ pairs rest

(* The values of the field in every observation, if every one has it *)
let ints_of f obs =
  let vs = List.filter_map (fun o -> List.assoc_opt f o.ints) obs in
  if List.length vs = List.length obs then Some vs else None

let all2 f g obs p =
  List.for_all
    (fun o ->
      match (List.assoc_opt f o.ints, List.assoc_opt g o.ints) with
      | Some a, Some b -> p a b
      | Some _, None | None, _ -> false)
    obs

(* Int fields of one type: named types never mix *)
let same_type (spec : spec) f g = List.assoc_opt f spec.fields = List.assoc_opt g spec.fields

let bounds f obs =
  match ints_of f obs with
  | Some (v :: vs) ->
      let lo = List.fold_left min v vs and hi = List.fold_left max v vs in
      if lo = hi then [ BinOp (Eq, Var f, IntLit lo) ]
      else [ BinOp (Gte, Var f, IntLit lo); BinOp (Lte, Var f, IntLit hi) ]
  | Some [] | None -> []

let relations spec fs obs =
  List.concat_map
    (fun (f, g) ->
      if not (same_type spec f g) then []
      else if all2 f g obs ( = ) then [ BinOp (Eq, Var f, Var g) ]
      else
        let one a b =
          if all2 a b obs ( < ) then [ BinOp (Lt, Var a, Var b) ]
          else if all2 a b obs ( <= ) then [ BinOp (Lte, Var a, Var b) ]
          else []
        in
        one f g @ one g f)
    (pairs fs)

let sums spec fs obs =
  List.concat_map
    (fun h ->
      List.concat_map
        (fun (f, g) ->
          if h = f || h = g || not (same_type spec f h && same_type spec g h) then []
          else
            let holds p =
              List.for_all
                (fun o ->
                  match
                    (List.assoc_opt f o.ints, List.assoc_opt g o.ints, List.assoc_opt h o.ints)
                  with
                  | Some a, Some b, Some c -> p (a + b) c
                  | (Some _ | None), _, _ -> false)
                obs
            in
            let sum = BinOp (Add, Var f, Var g) in
            if holds ( = ) then [ BinOp (Eq, sum, Var h) ]
            else if holds ( <= ) then [ BinOp (Lte, sum, Var h) ]
            else [])
        (pairs fs))
    fs

let bool_values fs obs =
  List.filter_map
    (fun f ->
      match List.filter_map (fun o -> List.assoc_opt f o.bools) obs with
      | b :: bs when List.length bs + 1 = List.length obs && List.for_all (( = ) b) bs ->
          Some (if b then Var f else Not (Var f))
      | _ :: _ | [] -> None)
    fs

let candidates (spec : spec) obs =
  match obs with
  | [] -> []
  | first :: _ ->
      let ints = List.map fst first.ints and bools = List.map fst first.bools in
      let fact ?state family score predicate = ({ state; predicate; family }, score) in
      let everywhere =
        List.map (fact Sum 55) (sums spec ints obs)
        @ List.map (fact Relation 50) (relations spec ints obs)
        @ List.map (fact Bound 20) (List.concat_map (fun f -> bounds f obs) ints)
      in
      let in_state s =
        match List.filter (fun o -> o.status = s) obs with
        | [] -> []
        | here ->
            let state = s in
            List.map (fact ~state Relation 40) (relations spec ints here)
            @ List.map (fact ~state State_bound 25) (List.concat_map (fun f -> bounds f here) ints)
            @ List.map (fact ~state State_value 35) (bool_values bools here)
      in
      everywhere @ List.concat_map in_state spec.states
