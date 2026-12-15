open Ears.Ast
open Symbolic_context

(* Every field as a Z3 term, under its field name. A Map field also has a
   key-membership array ["m__keys"]; a sub-machine Map has a status array
   ["m__status"] holding each child's state index. *)
type state = (string * Z3.Expr.expr) list

let keys_name name = name ^ "__keys"
let status_name name = name ^ "__status"
let entry_name name value = name ^ "[" ^ value ^ "]"

let is_field_term name aux =
  aux = name
  || aux = keys_name name
  || aux = status_name name
  || String.starts_with ~prefix:(name ^ "[") aux

(* No field has these names: fields are identifiers *)
let held_name resource = "held:" ^ resource
let monitor_name rule_id = "monitor:" ^ rule_id
let tracked_name command = "tracked:" ^ command
let outstanding_name command = "outstanding:" ^ command
let superseded_name command = "superseded:" ^ command

let fresh_state t ~tag : state =
  let ghost name sort =
    let symbol = if tag = "" then name else name ^ "@" ^ tag in
    (name, Z3.Expr.mk_const_s t.ctx symbol sort)
  in
  List.concat_map
    (fun (name, ty) ->
      (* A field's auxiliary arrays are owned with it *)
      let owned = if shares_field t name then Fun.id else own_symbol t in
      let mk aux sort =
        let symbol = if tag = "" then owned aux else owned aux ^ "@" ^ tag in
        (aux, Z3.Expr.mk_const_s t.ctx symbol sort)
      in
      match ty with
      (* A total map over a finite enum is scalarized into one term per
         enum value so Z3 avoids array-theory overhead *)
      | TMap (TEnum e, vt) ->
          let vsort = sort_of_ty t vt in
          List.map (fun (v, _) -> mk (entry_name name v) vsort) (enum_sort t e).values
      | TMap (kt, vt) ->
          let base = mk name (sort_of_ty t ty) in
          let keys =
            mk (keys_name name)
              (Z3.Z3Array.mk_sort t.ctx (sort_of_ty t kt) (Z3.Boolean.mk_sort t.ctx))
          in
          let status =
            match vt with
            | TRef _ ->
                [
                  mk (status_name name)
                    (Z3.Z3Array.mk_sort t.ctx (sort_of_ty t kt)
                       (Z3.Arithmetic.Integer.mk_sort t.ctx));
                ]
            | TInt | TBool | TString | TState _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> []
          in
          base :: keys :: status
      | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ ->
          [ mk name (sort_of_ty t ty) ])
    t.spec.fields
  (* A configuration value is a term of every state, under its name, that
     no step changes: one value for a whole path *)
  @ List.map
      (fun c ->
        let owned =
          if shares_field t c.config_name then c.config_name else own_symbol t c.config_name
        in
        let symbol = if tag = "" then owned else owned ^ "@" ^ tag in
        (c.config_name, Z3.Expr.mk_const_s t.ctx symbol (sort_of_ty t c.config_ty)))
      t.spec.configs
  @ List.map (fun r -> ghost (held_name r) (Z3.Arithmetic.Integer.mk_sort t.ctx)) t.resources
  @ List.map (fun (id, _) -> ghost (monitor_name id) (Z3.Boolean.mk_sort t.ctx)) t.monitors
  @ List.concat_map
      (fun c ->
        [
          ghost (tracked_name c.command) (sort_of_ty t c.key_ty);
          ghost (outstanding_name c.command) (Z3.Boolean.mk_sort t.ctx);
          ghost (superseded_name c.command) (Z3.Boolean.mk_sort t.ctx);
        ])
      t.correlations

let term (state : state) name =
  match List.assoc_opt name state with
  | Some z -> z
  | None ->
      invalid_arg
        ("Symbolic.term: no term for " ^ name
       ^ ": the type checker guarantees every name read is declared")

let field = term

let field_terms (state : state) name =
  List.filter_map (fun (n, z) -> if is_field_term name n then Some z else None) state

let status state = term state state_field
let resources t = t.resources
let effects t = t.effects
let held state resource = term state (held_name resource)

let set_term (state : state) name z : state =
  List.map (fun (n, z') -> if n = name then (n, z) else (n, z')) state

let set_field = set_term
let set_held state resource z = set_term state (held_name resource) z
let monitors t = t.monitors
let monitor state rule_id = term state (monitor_name rule_id)
let set_monitor state rule_id z = set_term state (monitor_name rule_id) z
let correlations t = t.correlations

type attempt = { tracked : Z3.Expr.expr; outstanding : Z3.Expr.expr; superseded : Z3.Expr.expr }

let attempt state command =
  {
    tracked = term state (tracked_name command);
    outstanding = term state (outstanding_name command);
    superseded = term state (superseded_name command);
  }

let set_attempt state command a =
  let state = set_term state (tracked_name command) a.tracked in
  let state = set_term state (outstanding_name command) a.outstanding in
  set_term state (superseded_name command) a.superseded

let terms (state : state) = List.map snd state

(* A payload field holds a value only in the states that declare it:
   elsewhere its constant is unconstrained and means nothing (the flat
   encoding of state-scoped fields) *)
let exists_in t (state : state) name =
  match field_scope t.spec name with
  | None -> None
  | Some states ->
      Some
        (Z3.Boolean.mk_or t.ctx
           (List.map
              (fun s -> Z3.Boolean.mk_eq t.ctx (term state state_field) (state_value t s))
              states))

(* Two states are equal when they agree on the status, on every field
   shared by all states and on the payload fields of their status *)
let equal t (a : state) (b : state) =
  Z3.Boolean.mk_and t.ctx
    (List.map2
       (fun (name, x) (_, y) ->
         let eq = Z3.Boolean.mk_eq t.ctx x y in
         match exists_in t a name with
         | None -> eq
         | Some held -> Z3.Boolean.mk_implies t.ctx held eq)
       a b)
