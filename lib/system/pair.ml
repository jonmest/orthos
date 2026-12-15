open Ears
open Ast
module P = Product
module I = Instances

type layout = { pop : string; copied : string list; shared : string list }

(* Two members of [pop] share their ancestors from some level up: the
   nearest [i] ancestors and the members themselves are two instances, the
   rest one *)
let layouts (product : P.t) pop =
  let lineage = P.lineage product pop in
  List.mapi
    (fun i _ ->
      {
        pop;
        copied = List.filteri (fun j _ -> j <= i) lineage;
        shared = List.filteri (fun j _ -> j > i) lineage;
      })
    lineage

(* --- What the product settles --- *)

type t = { layout : layout; product : P.t; spec : Ast.spec }

let make ?(anonymous = Anonymous.none) (checked : Check.checked) layout =
  let product = P.with_copies checked.product layout.copied in
  if Anonymous.is_none anonymous then
    { layout; product; spec = Generic.spec_of product (I.groups product checked.rules) }
  else
    let product, spec = Anonymous.build anonymous checked product in
    { layout; product; spec }

let goal t (i : Check.invariant) =
  let shared = List.map (fun a -> (P.copy_name a, a)) t.layout.shared in
  BinOp
    ( Or,
      Not (BinOp (And, Var (P.present i.pop), Var (P.present (P.copy_name i.pop)))),
      I.rename ~per:[] shared i.holds )
