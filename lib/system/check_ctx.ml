open Ears
open Ast
module S = System_ast
module P = Product

type ctx = { product : P.t; found : Finding.finding list ref }

let report ctx ?(severity = Finding.Error) kind ~ids ~line fmt =
  Printf.ksprintf
    (fun message -> ctx.found := Finding.make ~line severity kind ids message :: !(ctx.found))
    fmt

(* A shape condition the proof for any number of members needs *)
type condition = S1 | S3 | S4 | S5 | S6 | S7 | V1

let condition_name = function
  | S1 -> "S1 (locality)"
  | S3 -> "S3 (conjunctive coordination)"
  | S4 -> "S4 (fixed parents)"
  | S5 -> "S5 (scoped broadcasts)"
  | S6 -> "S6 (atomicity)"
  | S7 -> "S7 (aggregates follow one member)"
  | V1 -> "outside v1"

let shape ctx ~ids ~line cond fmt =
  Printf.ksprintf
    (fun message -> report ctx SystemShape ~ids ~line "%s: %s" (condition_name cond) message)
    fmt

let show = S.string_of_expr

(* --- Scopes --- *)

type scope = {
  ids : string list;
  line : int;
  params : S.param list;
  bound : (string * string) list;  (** a member variable and its population *)
  addressed : (string * expr) list;  (** a population and the key of the instance addressed *)
  created : string option;  (** the population whose addressed instance the rule creates *)
  in_body : bool;  (** inside a quantifier: only the member's own context *)
}

let component ctx name = P.find ctx.product name

let is_singleton ctx name =
  match component ctx name with Some c -> not (P.is_population c) | None -> false

let is_population ctx name =
  match component ctx name with Some c -> P.is_population c | None -> false

let find_param scope name = List.find_opt (fun (p : S.param) -> p.param_name = name) scope.params

let member_alias ctx alias =
  List.find_opt (fun (c : P.component) -> c.decl.spec_alias = alias) ctx.product.components

let definitions_alias ctx alias =
  List.exists (fun (i : import_decl) -> i.import_alias = alias) ctx.product.base.uses

(* [m.via] for a member variable [m] whose population is a child of [pop]
   by [via]: the instance of [pop] that is the member's parent (a copy's
   parent may be a copy too) *)
let parent_of_member ctx scope ~pop = function
  | FieldAccess (Var m, f) -> (
      match Option.bind (List.assoc_opt m scope.bound) (component ctx) with
      | Some child -> (
          match P.parent ctx.product child with
          | Some (parent, via) when P.origin parent = pop && via = f -> Some (P.name parent)
          | Some _ | None -> None)
      | None -> None)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

let addressed_key scope ~pop k =
  (not scope.in_body)
  && match List.assoc_opt pop scope.addressed with Some k' -> k = k' | None -> false

let not_addressed ctx scope what =
  if scope.in_body then
    shape ctx ~ids:scope.ids ~line:scope.line S1
      "%s reads %s, which is neither the member nor one of its ancestors (read the parent as \
       P[m.via]): the proof tracks one member with its context, so a read of a sibling or of \
       another instance is not covered for every number of members"
      (match scope.ids with id :: _ -> id | [] -> "this expression")
      what
  else
    shape ctx ~ids:scope.ids ~line:scope.line S1
      "%s reads %s, an instance the rule does not address: a rule reads the instances it creates \
       or steps (and their parents) and the singletons, so that the generic product has a value \
       for each"
      (match scope.ids with id :: _ -> id | [] -> "this expression")
      what

(* The component an instance expression denotes *)
let entity ctx scope base =
  match base with
  | Var x when is_singleton ctx x -> Some x
  | Var m when List.mem_assoc m scope.bound -> Some (List.assoc m scope.bound)
  | Var x when is_population ctx x ->
      report ctx TypeMismatch ~ids:scope.ids ~line:scope.line
        "%s holds every member of %s: read one, as %s[key].field (or quantify: all m in %s (...))" x
        x x x;
      None
  | Index (Var pop, k) when is_population ctx pop -> (
      match parent_of_member ctx scope ~pop k with
      | Some parent -> Some parent
      | None ->
          if addressed_key scope ~pop k then (
            if scope.created = Some pop then
              shape ctx ~ids:scope.ids ~line:scope.line S1
                "%s reads %s, which this rule creates: a value of the new member is set by `with`, \
                 not read before it exists"
                (match scope.ids with id :: _ -> id | [] -> "the rule")
                (show base);
            Some pop)
          else (
            not_addressed ctx scope (show base);
            None))
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      report ctx UnknownName ~ids:scope.ids ~line:scope.line
        "%s is not a component instance: name a singleton (host), a member variable or P[key]"
        (show base);
      None
