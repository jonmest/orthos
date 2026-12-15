open Ears
open Ast
module S = System_ast
module P = Product
open Check_ctx
open Check_components
open Check_rules

type target = Check_types.target =
  | Created of { comp : string; values : (string * expr) list; step : (string * expr list) option }
  | Stepped of { comp : string; event : string; args : expr list }
  | Stepped_every of { comp : string; event : string; args : expr list }

type rule = Check_types.rule = {
  source : S.rule;
  selection : expr list;
  acceptance : (string * expr) list;
  selectable : bool;
  addressing : (string * expr) list;
  targets : target list;
}

type accumulator = Check_types.accumulator = {
  acc : string;
  counted : string;
  per_parent : bool;
  condition : expr;
  value : expr;
}

type shape = Check_types.shape =
  | One
  | Two
  | Cap of { bound : int; per_parent : bool }
  | Aggregate of accumulator list

type invariant = Check_types.invariant = {
  inv : S.invariant;
  pop : string;
  shape : shape;
  holds : expr;
}

type checked = Check_types.checked = {
  product : P.t;
  rules : rule list;
  invariants : invariant list;
}

let check_ids ctx =
  let seen = Hashtbl.create 16 in
  let one id line =
    if Hashtbl.mem seen id then
      report ctx DuplicateRuleId ~ids:[ id ] ~line "the rule ID %s is used twice" id;
    Hashtbl.replace seen id ()
  in
  List.iter (fun (r : S.rule) -> one r.id r.line) ctx.product.system.rules;
  List.iter (fun (i : S.invariant) -> one i.inv_id i.inv_line) ctx.product.system.invariants

(* Two invariants that count or sum the same members the same way share
   one accumulator, so that a proof sees they are equal *)
let share_accumulators invariants =
  let canonical = Hashtbl.create 8 in
  let name (a : accumulator) =
    let key = (a.counted, a.per_parent, a.condition, a.value) in
    match Hashtbl.find_opt canonical key with
    | Some n -> n
    | None ->
        Hashtbl.add canonical key a.acc;
        a.acc
  in
  List.map
    (fun (i : invariant) ->
      match i.shape with
      | Aggregate accs ->
          let renamed = List.map (fun (a : accumulator) -> (a.acc, name a)) accs in
          {
            i with
            shape = Aggregate (List.map (fun (a : accumulator) -> { a with acc = name a }) accs);
            holds =
              map_expr
                (function
                  | Var v as e -> (
                      match List.assoc_opt v renamed with Some n -> Var n | None -> e)
                  | ( IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _
                    | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
                      e)
                i.holds;
          }
      | One | Two | Cap _ -> i)
    invariants

let check (loaded : Load.t) =
  let product = P.make loaded in
  let ctx = { product; found = ref [] } in
  check_components ctx;
  let structural = Finding.has_errors !(ctx.found) in
  check_events ctx;
  check_ids ctx;
  let result =
    if structural then None
    else
      let addressing_of_event = event_addressing ctx in
      let rules = List.filter_map (check_rule ctx ~addressing_of_event) product.system.rules in
      let invariants =
        share_accumulators (List.filter_map (Check_invariants.check ctx) product.system.invariants)
      in
      if Finding.has_errors !(ctx.found) then None else Some { product; rules; invariants }
  in
  (result, List.rev !(ctx.found))
