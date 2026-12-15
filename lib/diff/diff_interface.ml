open Ears.Ast
open Smt
module Ts = Transition_system
module F = Ears.Finding
open Diff_types

(* Named declarations added, removed, or declared differently *)
let declarations item ~name ~text before after =
  let find x xs = List.find_opt (fun y -> name y = name x) xs in
  List.filter_map
    (fun x ->
      match find x after with
      | None -> Some { item; name = name x; delta = Removed (text x) }
      | Some y when text x <> text y ->
          Some { item; name = name x; delta = Changed { before = text x; after = text y } }
      | Some _ -> None)
    before
  @ List.filter_map
      (fun y ->
        match find y before with
        | None -> Some { item; name = name y; delta = Added (text y) }
        | Some _ -> None)
      after

let renamed item ~before ~after =
  if before = after then [] else [ { item; name = before; delta = Changed { before; after } } ]

(* A command as declared: its payload, its role, the events that reply
   to it and what it does to resources *)
let command_text (spec : spec) s =
  let effect_text = function
    | Acquire r -> "acquires " ^ r
    | Release r -> "releases " ^ r
    | Release_all r -> "releases all " ^ r
  in
  let role_text = function Persists -> "persists" | Irreversible -> "irreversible" in
  String.concat " "
    (string_of_signature s
     :: Option.to_list (Option.map role_text (List.assoc_opt s.sig_name spec.roles))
    @ (match replies_of spec s.sig_name with
      | [] -> []
      | events -> [ "replies " ^ String.concat " | " events ])
    @ (match correlation_of spec s.sig_name with Some k -> [ "correlated by " ^ k ] | None -> [])
    @ List.map effect_text (effects_of spec s.sig_name))

(* An event as declared: its params, and whether it may be delivered more
   than once *)
let event_text (spec : spec) s =
  if List.mem s.sig_name spec.at_least_once then string_of_signature s ^ " at-least-once"
  else string_of_signature s

(* A field and its type, and the states it exists in when it is part of
   their payloads: moving a field into or out of a state changes it *)
let field_text (spec : spec) f ty =
  let scope =
    match field_scope spec f with
    | Some states -> Printf.sprintf " (in %s)" (String.concat ", " states)
    | None -> ""
  in
  f ^ ": " ^ string_of_ty ty ^ scope

(* A constant, configuration value or named predicate as declared; a
   shared definition under its qualified name, so a change to a
   definitions file shows in every spec that imports it *)
let const_text c =
  Printf.sprintf "const %s: %s = %s" c.const_name (string_of_ty c.const_ty)
    (string_of_expr c.const_value)

let config_text c =
  Printf.sprintf "config %s: %s%s" c.config_name (string_of_ty c.config_ty)
    (match c.config_where with Some w -> " where " ^ string_of_expr w | None -> "")

let predicate_text p =
  Printf.sprintf "define %s(%s) = %s" p.pred_name
    (String.concat ", " (List.map (fun (x, t) -> x ^ ": " ^ string_of_ty t) p.pred_params))
    (string_of_expr p.pred_body)

(* A pure function's signature: its contract is compared clause by clause *)
let fn_signature_text f =
  Printf.sprintf "pure fn %s(%s) -> %s" f.fn_name
    (String.concat ", " (List.map (fun (x, t) -> x ^ ": " ^ string_of_ty t) f.fn_params))
    (string_of_ty f.fn_result)

let interface (o : spec) (n : spec) =
  let user_fields (s : spec) = List.filter (fun (f, _) -> f <> state_field) s.fields in
  renamed Domain ~before:o.domain ~after:n.domain
  @ renamed Entity ~before:o.entity_name ~after:n.entity_name
  @ declarations State ~name:Fun.id ~text:Fun.id o.states n.states
  @ declarations Terminal ~name:Fun.id
      ~text:(fun s -> "terminal " ^ s)
      (terminal_states o) (terminal_states n)
  @ declarations Field
      ~name:(fun (_, (f, _)) -> f)
      ~text:(fun (spec, (f, ty)) -> field_text spec f ty)
      (List.map (fun f -> (o, f)) (user_fields o))
      (List.map (fun f -> (n, f)) (user_fields n))
  @ declarations Enum
      ~name:(fun e -> e.enum_name)
      ~text:(fun e -> Printf.sprintf "%s { %s }" e.enum_name (String.concat ", " e.enum_values))
      o.enums n.enums
  @ declarations Event
      ~name:(fun (_, s) -> s.sig_name)
      ~text:(fun (spec, s) -> event_text spec s)
      (List.map (fun s -> (o, s)) o.events)
      (List.map (fun s -> (n, s)) n.events)
  @ declarations Command
      ~name:(fun (_, s) -> s.sig_name)
      ~text:(fun (spec, s) -> command_text spec s)
      (List.map (fun s -> (o, s)) o.commands)
      (List.map (fun s -> (n, s)) n.commands)
  @ declarations Import
      ~name:(fun i -> i.import_alias)
      ~text:(fun i -> Printf.sprintf "%s from %S" i.import_alias i.import_path)
      (o.imports @ o.uses) (n.imports @ n.uses)
  @ declarations Const ~name:(fun c -> c.const_name) ~text:const_text o.consts n.consts
  @ declarations Config ~name:(fun c -> c.config_name) ~text:config_text o.configs n.configs
  @ declarations Definition
      ~name:(fun p -> p.pred_name)
      ~text:predicate_text o.predicates n.predicates
  @ declarations Type
      ~name:(fun d -> d.type_named.named_name)
      ~text:(fun d -> string_of_named d.type_named)
      o.types n.types
  @ declarations Function ~name:(fun f -> f.fn_name) ~text:fn_signature_text o.fns n.fns

(* The values an Int slot of the type admits; [None] for a slot that is
   not an Int *)
let int_range ty =
  match erase ty with
  | TInt -> Some (Option.value (range_of ty) ~default:{ lo = None; hi = None })
  | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> None

let describe_range ty =
  match ty with
  | TNamed n -> describe_named n
  | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TSet _ | TMap _ -> string_of_ty ty

(* The Int slots both specs declare whose range changed: a stored field,
   an event param or a configuration value *)
let ranges (o : spec) (n : spec) =
  let change slot before after =
    match (int_range before, int_range after) with
    | Some rb, Some ra when rb <> ra ->
        let shift =
          if range_contains rb ra then Narrowed else if range_contains ra rb then Widened else Moved
        in
        Some { slot; before = describe_range before; after = describe_range after; shift }
    | (Some _ | None), (Some _ | None) -> None
  in
  let both xs ys f = List.filter_map (fun (k, x) -> Option.bind (List.assoc_opt k ys) (f k x)) xs in
  both o.fields n.fields (fun f before after -> change (Stored f) before after)
  @ List.concat
      (both
         (List.map (fun (s : signature) -> (s.sig_name, s.sig_params)) o.events)
         (List.map (fun (s : signature) -> (s.sig_name, s.sig_params)) n.events)
         (fun event before after ->
           Some (both before after (fun param b a -> change (Param { event; param }) b a))))
  @ both
      (List.map (fun c -> (c.config_name, c.config_ty)) o.configs)
      (List.map (fun c -> (c.config_name, c.config_ty)) n.configs)
      (fun c before after -> change (Configured c) before after)

let slot_name = function
  | Stored f -> "field " ^ f
  | Param { event; param } -> Printf.sprintf "event %s(%s)" event param
  | Configured c -> "config " ^ c

(* A stored field whose range is no longer as narrow: the proofs that
   assumed its bounds of every stored value do not carry over *)
let loosened t =
  List.filter_map
    (fun r ->
      match (r.slot, r.shift) with
      | Stored _, (Widened | Moved) -> Some ("range of " ^ slot_name r.slot)
      | Stored _, Narrowed | (Param _ | Configured _), (Narrowed | Widened | Moved) -> None)
    t.ranges
