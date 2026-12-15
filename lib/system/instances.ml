open Ears
open Ast
module S = System_ast
module P = Product

(* --- Which instance an expression is about --- *)

(* For each population, the instance meant, first match winning *)
type renaming = (string * string) list

(* [c.f], [c#present], [c.p]: the component and the rest *)
let split name =
  let cut =
    match (String.index_opt name '.', String.index_opt name '#') with
    | Some i, Some j -> Some (min i j)
    | Some i, None | None, Some i -> Some i
    | None, None -> None
  in
  Option.map (fun i -> (String.sub name 0 i, String.sub name i (String.length name - i))) cut

let rename_name (renaming : renaming) name =
  match split name with
  | Some (c, rest) -> ( match List.assoc_opt c renaming with Some c' -> c' ^ rest | None -> name)
  | None -> name

(* [per] gives the population a per-member param holds values for: the
   second instance's value is a param of its own *)
let rename ~per (renaming : renaming) =
  map_expr (function
    | Var v -> (
        match List.assoc_opt v per with
        | Some pop -> (
            match List.assoc_opt pop renaming with
            | Some inst -> Var (P.instance_param ~pop ~inst v)
            | None -> Var v)
        | None -> Var (rename_name renaming v))
    | Call (f, args) -> Call (rename_name renaming f, args)
    | ( IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
      | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ ) as e ->
        e)

let instances (product : P.t) pop =
  List.filter_map
    (fun (c : P.component) -> if P.origin c = pop then Some (P.name c) else None)
    product.components

(* An instance and its ancestors, each as the instance of its population *)
let chain (product : P.t) inst : renaming =
  List.map (fun c -> (P.origin (P.component product c), c)) (P.lineage product inst)

let instantiate product ~pop holds =
  List.map (fun inst -> rename ~per:[] (chain product inst) holds) (instances product pop)

(* The ways to pick an instance of each addressed population, consistent
   with the parents: a member addressed with its parent is its parent's
   child *)
let variants product addressing =
  List.fold_left
    (fun acc (pop, _) ->
      List.concat_map
        (fun (so_far : renaming) ->
          List.filter_map
            (fun inst ->
              let ch = chain product inst in
              let agrees (p, i) =
                match List.assoc_opt p so_far with Some i' -> i = i' | None -> true
              in
              if List.for_all agrees ch then
                Some (so_far @ List.filter (fun (p, _) -> not (List.mem_assoc p so_far)) ch)
              else None)
            (instances product pop))
        acc)
    [ [] ] addressing

(* --- The rules over the instances --- *)

let target product ~per (renaming : renaming) addressing (t : Check.target) : Check.target list =
  let at = rename ~per renaming in
  let instance comp = Option.value (List.assoc_opt comp renaming) ~default:comp in
  match t with
  | Stepped { comp; event; args } ->
      [ Stepped { comp = instance comp; event; args = List.map at args } ]
  | Created { comp; values; step } ->
      [
        Created
          {
            comp = instance comp;
            values = List.map (fun (f, v) -> (f, at v)) values;
            step = Option.map (fun (e, args) -> (e, List.map at args)) step;
          };
      ]
  | Stepped_every { comp; event; args } ->
      (* [on k] steps the children of the addressed parent only *)
      List.filter_map
        (fun inst ->
          let scoped =
            match P.parent product (P.component product inst) with
            | Some (parent, _) when List.mem_assoc (P.origin parent) addressing ->
                List.assoc_opt (P.origin parent) renaming = Some (P.name parent)
            | Some _ | None -> true
          in
          if scoped then
            Some
              (Check.Stepped_every
                 {
                   comp = inst;
                   event;
                   args = List.map (rename ~per (chain product inst @ renaming)) args;
                 })
          else None)
        (instances product comp)

let rule product (renaming : renaming) (r : Check.rule) : Check.rule =
  let per =
    match S.find_event product.P.system r.source.event with Some e -> S.per_params e | None -> []
  in
  let at = rename ~per renaming in
  {
    r with
    selection = List.map at r.selection;
    (* [all m in P] holds of every instance, each read in its own context *)
    acceptance =
      List.concat_map
        (fun (pop, e) ->
          List.map (fun inst -> (inst, rename ~per (chain product inst) e)) (instances product pop))
        r.acceptance;
    addressing =
      List.map
        (fun (pop, k) -> (Option.value (List.assoc_opt pop renaming) ~default:pop, at k))
        r.addressing;
    targets = List.concat_map (target product ~per renaming r.addressing) r.targets;
  }

let groups (product : P.t) (rules : Check.rule list) =
  List.concat_map
    (fun (e : S.event) ->
      match List.filter (fun (r : Check.rule) -> r.source.event = e.ev_name) rules with
      | [] -> []
      | first :: _ as of_event ->
          List.map
            (fun renaming -> List.map (rule product renaming) of_event)
            (variants product first.addressing))
    product.system.events
