(* Checks of the initial and terminal declarations. *)

open Ast
open Finding
open Typecheck_env
open Infer

(* The initial declaration names a declared state, and its predicate is
   Bool over the entity's scalar fields: Set and Map fields start empty. *)
let check_initial ctx =
  let init = ctx.spec.initial in
  let scope =
    { top with ids = [ initial_id ]; line = Some init.init_line; callable = ctx.spec.predicates }
  in
  resolve_state ctx scope init.init_state;
  let scope = { scope with pinned = Some init.init_state; admitted = [ init.init_state ] } in
  Option.iter
    (fun predicate ->
      check_bool ctx scope "the initial predicate" predicate;
      List.iter
        (fun v ->
          match List.assoc_opt v ctx.spec.fields with
          | Some ty when starts_empty ty ->
              error ctx scope InvalidInitial
                "the initial predicate cannot constrain %s: Set and Map fields start empty (except \
                 maps keyed by an enum)"
                v
          | Some _ | None -> ())
        (List.sort_uniq String.compare (Unused_decls.expr_vars ctx.spec [] predicate)))
    init.init_where

(* The terminal declaration names declared states, each once *)
let check_terminal ctx =
  Option.iter
    (fun t ->
      let scope = { top with line = Some t.terminal_line } in
      List.iter (resolve_state ctx scope) t.terminal_states;
      List.iter
        (fun s -> error ctx scope DuplicateDeclaration "terminal state %s is listed twice" s)
        (duplicates t.terminal_states))
    ctx.spec.terminal
