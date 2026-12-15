let max_samples = 1000

module Tuples = Set.Make (struct
  type t = Ears.Ast.expr list

  let compare = compare
end)

let for_fn (model : Model.Ir.model) (f : Ears.Ast.fn_decl) =
  let z3_vectors = Smt.Fn_vectors.synthesize ~enums:model.enums f in
  let cartesian = Model.Ir.samples model f in
  let add (seen, kept, count) tuple =
    if count < max_samples && not (Tuples.mem tuple seen) then
      (Tuples.add tuple seen, tuple :: kept, count + 1)
    else (seen, kept, count)
  in
  let _, kept, _ = List.fold_left add (Tuples.empty, [], 0) (z3_vectors @ cartesian) in
  List.rev kept
