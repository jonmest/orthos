open Ears
open Ast
module P = Product
module I = Instances

(* --- Layouts --- *)

(* At each level of the lineage, which of the members' chains coincide:
   the members' own instances are all distinct, and two chains that meet
   at one level share every level above it *)
type layout = { pop : string; levels : (string * int list list) list }

(* Every way to split a list into non-empty blocks, each block in the
   list's order *)
let rec partitions = function
  | [] -> [ [] ]
  | x :: rest ->
      List.concat_map
        (fun blocks ->
          ([ x ] :: blocks)
          :: List.mapi (fun i _ -> List.mapi (fun j b -> if i = j then x :: b else b) blocks) blocks)
        (partitions rest)

(* Blocks in the order of their first member, so that the block of member
   1 is block 1 at every level *)
let ordered blocks = List.sort compare (List.map (List.sort compare) blocks)

let layouts (product : P.t) ~pop ~members ~per_parent =
  let own = List.init members (fun i -> [ i + 1 ]) in
  let rec above blocks = function
    | [] -> [ [] ]
    | anc :: rest ->
        let merged =
          if per_parent then [ [ List.concat blocks ] ]
          else List.map (fun p -> List.map List.concat p) (partitions blocks)
        in
        List.concat_map
          (fun next ->
            let next = ordered next in
            List.map (fun levels -> (anc, next) :: levels) (above next rest))
          merged
  in
  match P.lineage product pop with
  | [] -> []
  | _ :: ancestors ->
      List.map (fun levels -> { pop; levels = (pop, own) :: levels }) (above own ancestors)

(* --- The product of a layout --- *)

let block_index blocks m =
  let rec go i = function
    | [] -> invalid_arg "Cap.block_index: a member outside the layout"
    | b :: rest -> if List.mem m b then i else go (i + 1) rest
  in
  go 1 blocks

let extras layout =
  let rec go = function
    | [] -> []
    | (pop, blocks) :: rest ->
        List.concat
          (List.mapi
             (fun i b ->
               if i = 0 then []
               else
                 [
                   {
                     P.of_pop = pop;
                     index = i + 1;
                     parent =
                       (match rest with
                       | (anc, above) :: _ ->
                           Some (P.instance_name anc (block_index above (List.hd b)))
                       | [] -> None);
                   };
                 ])
             blocks)
        @ go rest
  in
  go layout.levels

type t = { layout : layout; product : P.t; spec : spec; members : string list }

let make ?(anonymous = Anonymous.none) (checked : Check.checked) layout =
  let product = P.with_instances checked.product (extras layout) in
  let members =
    match layout.levels with
    | (pop, blocks) :: _ -> List.mapi (fun i _ -> P.instance_name pop (i + 1)) blocks
    | [] -> []
  in
  if Anonymous.is_none anonymous then
    { layout; product; spec = Generic.spec_of product (I.groups product checked.rules); members }
  else
    let product, spec = Anonymous.build anonymous checked product in
    { layout; product; spec; members }

(* No [bound + 1] members all satisfy the condition *)
let goal t (i : Check.invariant) =
  let one inst =
    BinOp (And, Var (P.present inst), I.rename ~per:[] (I.chain t.product inst) i.holds)
  in
  match List.map one t.members with
  | [] -> BoolLit true
  | first :: rest -> Not (List.fold_left (fun acc e -> BinOp (And, acc, e)) first rest)
