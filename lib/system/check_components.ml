open Ears
open Ast
module S = System_ast
module P = Product
open Check_ctx

let check_member_support ctx (c : P.component) =
  let ids = [ P.name c ] and line = c.decl.comp_line in
  if c.spec.imports <> [] then
    shape ctx ~ids ~line V1
      "%s's spec imports sub-machines; a member with sub-machines is not supported yet" (P.name c);
  List.iter
    (fun (f, ty) ->
      let rec bad = function
        | TState _ -> f <> state_field
        | TRef _ -> true
        | TSet t -> bad t
        | TMap (k, v) -> bad k || bad v
        | TInt | TBool | TString | TEnum _ | TNamed _ -> false
      in
      if bad ty then
        shape ctx ~ids ~line V1
          "%s's field %s has type %s; State-typed fields and sub-machines are not supported in \
           members yet"
          (P.name c) f (string_of_ty ty))
    c.spec.fields

(* S4: a parent link is set when the member is created, and never again *)
let check_parent_link ctx (c : P.component) (p : S.parent) =
  let ids = [ P.name c ] and line = c.decl.comp_line in
  match component ctx p.parent_pop with
  | None -> report ctx UnknownName ~ids ~line "unknown population %s" p.parent_pop
  | Some parent when not (P.is_population parent) ->
      report ctx TypeMismatch ~ids ~line
        "%s is a singleton; a parent is a population (many ... by K)" p.parent_pop
  | Some parent -> (
      let before =
        let rec go = function
          | [] -> false
          | (d : S.component) :: rest ->
              if d.name = p.parent_pop then true else if d.name = P.name c then false else go rest
        in
        go ctx.product.system.components
      in
      if not before then
        report ctx UnknownName ~ids ~line "declare the population %s before its child %s"
          p.parent_pop (P.name c);
      match List.assoc_opt p.via c.spec.fields with
      | None ->
          report ctx UnknownName ~ids ~line "%s has no field %s to link it to its %s%s"
            c.decl.spec_alias p.via p.parent_pop
            (Typecheck.suggest p.via (List.map fst c.spec.fields))
      | Some ty ->
          (match P.key_ty parent with
          | Some k when not (same_ty c.spec c.spec ty k) ->
              report ctx TypeMismatch ~ids ~line "%s.%s is %s, but %s is keyed by %s" (P.name c)
                p.via (string_of_ty ty) p.parent_pop (string_of_ty k)
          | Some _ | None -> ());
          if is_payload_field c.spec p.via then
            shape ctx ~ids ~line S4
              "the parent link %s exists only in some states of %s: it must hold the parent's key \
               in every state, or the member's context would be undefined"
              p.via c.decl.spec_alias;
          let initial = c.spec.initial.init_state in
          let writers =
            List.filter_map
              (fun (r : Ast.rule) ->
                match r.kind with
                | EventDriven { guard; outcome = Transition { updates; _ }; _ }
                  when List.mem_assoc p.via updates ->
                    Some (r, guard_states c.spec guard)
                | EventDriven { outcome = Transition _ | Reject _ | Ignore _; _ }
                | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
                    None)
              c.spec.rules
          in
          List.iter
            (fun ((r : Ast.rule), states) ->
              if List.exists (fun s -> s <> initial) states then
                shape ctx ~ids ~line S4
                  "%s's rule %s writes the parent link %s outside the initial state %s (it can \
                   fire in %s): a member that moves to another %s leaves the subtree the proof \
                   tracked it in"
                  c.decl.spec_alias r.id p.via initial
                  (String.concat ", " (List.filter (fun s -> s <> initial) states))
                  p.parent_pop)
            writers;
          if writers <> [] then
            List.iter
              (fun (r : Ast.rule) ->
                match r.kind with
                | EventDriven { outcome = Transition { target = Goto s; _ }; _ } when s = initial ->
                    shape ctx ~ids ~line S4
                      "%s's rule %s moves a member back to its initial state %s, where %s may \
                       write the parent link %s again"
                      c.decl.spec_alias r.id initial
                      (String.concat ", " (List.map (fun ((w : Ast.rule), _) -> w.id) writers))
                      p.via
                | EventDriven
                    { outcome = Transition { target = Goto _ | Stay; _ } | Reject _ | Ignore _; _ }
                | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
                    ())
              c.spec.rules)

let check_components ctx =
  let sys = ctx.product.system in
  let seen = Hashtbl.create 8 in
  List.iter
    (fun (d : S.component) ->
      let ids = [ d.name ] and line = d.comp_line in
      if Hashtbl.mem seen d.name then
        report ctx DuplicateDeclaration ~ids ~line "component %s is declared twice" d.name;
      Hashtbl.replace seen d.name ();
      match component ctx d.name with
      | None ->
          report ctx UnknownName ~ids ~line "%s: no member spec is imported as %s%s" d.name
            d.spec_alias
            (Typecheck.suggest d.spec_alias
               (List.map (fun (i : import_decl) -> i.import_alias) sys.imports))
      | Some c -> (
          check_member_support ctx c;
          match d.kind with
          | One -> ()
          | Many { key; parent } -> (
              (match key with
              | TInt | TString -> ()
              | TBool | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _ ->
                  report ctx TypeMismatch ~ids ~line "%s is keyed by %s; keys are Int or String"
                    d.name (string_of_ty key));
              match parent with Some p -> check_parent_link ctx c p | None -> ())))
    sys.components

let check_events ctx =
  let seen = Hashtbl.create 8 in
  List.iter
    (fun (e : S.event) ->
      let ids = [ e.ev_name ] and line = e.ev_line in
      if Hashtbl.mem seen e.ev_name then
        report ctx DuplicateDeclaration ~ids ~line "event %s is declared twice" e.ev_name;
      Hashtbl.replace seen e.ev_name ();
      let names = Hashtbl.create 8 in
      List.iter
        (fun (p : S.param) ->
          if Hashtbl.mem names p.param_name then
            report ctx DuplicateDeclaration ~ids ~line "%s declares the param %s twice" e.ev_name
              p.param_name;
          Hashtbl.replace names p.param_name ();
          (match p.per with
          | Some pop when not (is_population ctx pop) ->
              report ctx UnknownName ~ids ~line "%s: per %s names no population" p.param_name pop
          | Some _ | None -> ());
          if Option.is_some (component ctx p.param_name) then
            report ctx DuplicateDeclaration ~ids ~line
              "the param %s has the name of a component; rename it" p.param_name)
        e.ev_params;
      if not (List.exists (fun (r : S.rule) -> r.event = e.ev_name) ctx.product.system.rules) then
        report ctx ~severity:Warning Unused ~ids ~line "event %s is declared but no rule handles it"
          e.ev_name)
    ctx.product.system.events
