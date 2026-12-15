let seed = 0

let solver ctx =
  let s = Z3.Solver.mk_solver ctx None in
  let p = Z3.Params.mk_params ctx in
  List.iter
    (fun name -> Z3.Params.add_int p (Z3.Symbol.mk_string ctx name) seed)
    [ "random_seed"; "smt.random_seed" ];
  Z3.Solver.set_parameters s p;
  s

(* The characters a String is built from, most preferred first: code point
   order within each class. Only if none fits (a guard that forces a
   control character) does the model's own character stay. *)
let alphabet =
  let range lo hi = List.init (hi - lo + 1) (fun i -> Char.chr (lo + i)) in
  let alnum = range 48 57 @ range 65 90 @ range 97 122 in
  alnum @ List.filter (fun c -> not (List.mem c alnum)) (range 32 126)

(* No call here has a timeout, so none can answer differently under load;
   Z3 giving up (unknown) counts as "no" and the walk goes on. *)
let sat solver assumptions = Z3.Solver.check solver assumptions = Z3.Solver.SATISFIABLE
let value solver z = Option.bind (Z3.Solver.get_model solver) (fun m -> Z3.Model.eval m z true)
let int_of z = int_of_string_opt (Z3.Arithmetic.Integer.numeral_to_string z)

(* Pin the characters of the String [z], whose length is fixed, one
   position at a time, each to the first alphabet character that fits *)
let pin_chars ctx solver z =
  let eq a b = Z3.Boolean.mk_eq ctx a b in
  let length =
    if sat solver [] then
      Option.map (fun v -> String.length (Z3.Seq.get_string ctx v)) (value solver z)
    else None
  in
  for i = 0 to Option.value length ~default:0 - 1 do
    let at =
      Z3.Seq.mk_seq_extract ctx z
        (Z3.Arithmetic.Integer.mk_numeral_i ctx i)
        (Z3.Arithmetic.Integer.mk_numeral_i ctx 1)
    in
    let is c = eq at (Z3.Seq.mk_string ctx (String.make 1 c)) in
    (* push/pop keeps each probe out of the solver *)
    let fits c =
      Z3.Solver.push solver;
      Z3.Solver.add solver [ is c ];
      let ok = sat solver [] in
      Z3.Solver.pop solver 1;
      ok
    in
    Option.iter (fun c -> Z3.Solver.add solver [ is c ]) (List.find_opt fits alphabet)
  done

(* Fix [measure] to its least value, by bisection from the value of some
   model *)
let fix_least ctx solver measure =
  let int n = Z3.Arithmetic.Integer.mk_numeral_i ctx n in
  let bound = if sat solver [] then Option.bind (value solver measure) int_of else None in
  Option.iter
    (fun bound ->
      let rec bisect lo hi =
        if lo >= hi then lo
        else
          let mid = lo + ((hi - lo) / 2) in
          if sat solver [ Z3.Arithmetic.mk_le ctx measure (int mid) ] then bisect lo mid
          else bisect (mid + 1) hi
      in
      Z3.Solver.add solver [ Z3.Boolean.mk_eq ctx measure (int (bisect 0 bound)) ])
    bound

(* Fix [z] to its least value: Ints by magnitude, then nonnegative; Bools
   false; Strings by length, then content *)
let minimize ctx solver z =
  Option.iter
    (fun measure ->
      fix_least ctx solver measure;
      match Z3.Sort.get_sort_kind (Z3.Expr.get_sort z) with
      | Z3enums.INT_SORT ->
          let nonneg = Z3.Arithmetic.mk_ge ctx z (Z3.Arithmetic.Integer.mk_numeral_i ctx 0) in
          if sat solver [ nonneg ] then Z3.Solver.add solver [ nonneg ]
      | Z3enums.BOOL_SORT -> ()
      | _ -> if Z3.Seq.is_string_sort ctx (Z3.Expr.get_sort z) then pin_chars ctx solver z)
    (Symbolic.size ctx z)

let model sym constraints ~shown =
  let ctx = Symbolic.context sym in
  let s = solver ctx in
  Symbolic.add sym s constraints;
  if sat s [] then begin
    List.iter (minimize ctx s) shown;
    if sat s [] then Z3.Solver.get_model s else None
  end
  else None
