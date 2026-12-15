open Ears.Ast
module F = Ears.Finding
module Emap = Ears.Equiv_map
module S = Smt.Symbolic
open Equiv_issue
open Equiv_env

(* One way a step on the event can go in a spec: a rule, or unhandled *)
type branch = {
  rule : rule option;
  outcome : outcome option;  (** [None]: unhandled *)
  fires : Z3.Expr.expr;
  post : S.state;
  args : (string * (ty * Z3.Expr.expr) list) list;  (** each command, its arguments *)
}

let event_rules (spec : spec) event =
  List.filter_map
    (fun (r : rule) ->
      match r.kind with
      | EventDriven { event = e; guard; outcome; _ } when e = event -> Some (r, guard, outcome)
      | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    spec.rules

let guard_of env sym st params = function Some g -> S.lower sym st params g | None -> truth env

let branches env sym st params event =
  let spec = S.spec sym in
  let rules = event_rules spec event in
  let guards = List.map (fun (_, g, _) -> guard_of env sym st params g) rules in
  let command_ty name =
    match find_signature name spec.commands with Some s -> List.map snd s.sig_params | None -> []
  in
  List.mapi
    (fun i ((r : rule), _, outcome) ->
      let earlier = List.filteri (fun j _ -> j < i) guards in
      let fires = conj env (List.nth guards i :: List.map (neg env) earlier) in
      let post, args =
        match outcome with
        | Transition { target; updates; commands } ->
            ( S.update sym st params ~target updates,
              List.map
                (fun c ->
                  ( c.cmd_name,
                    List.combine (command_ty c.cmd_name)
                      (List.map (S.lower sym st params) c.cmd_args) ))
                commands )
        | Reject _ | Ignore _ -> (st, [])
      in
      { rule = Some r; outcome = Some outcome; fires; post; args })
    rules
  @ [
      {
        rule = None;
        outcome = None;
        fires = conj env (List.map (neg env) guards);
        post = st;
        args = [];
      };
    ]

(* The two branches give the same result, under a condition; [None]:
   never *)
let compatible env (bo : branch) (bn : branch) =
  match (bo.outcome, bn.outcome) with
  | None, None -> Some (truth env)
  | Some (Reject a), Some (Reject b) | Some (Ignore a), Some (Ignore b) ->
      if a = b then Some (truth env) else None
  | Some (Transition _), Some (Transition _) ->
      let names b = List.map (fun (c, args) -> (c, List.length args)) b.args in
      if names bo <> names bn then None
      else
        Some
          (conj env
             (maps env bo.post bn.post
             :: List.concat
                  (List.map2
                     (fun (_, xs) (_, ys) ->
                       List.map2 (fun (_, a) (_, b) -> Z3.Boolean.mk_eq env.ctx a b) xs ys)
                     bo.args bn.args)))
  | (None | Some (Transition _ | Reject _ | Ignore _)), _ -> None

let describe sym model (b : branch) =
  let rule = match b.rule with Some r -> r.id | None -> "" in
  match b.outcome with
  | None -> "leaves it unhandled"
  | Some (Reject reason) -> Printf.sprintf "rejects it (%s) with %S" rule reason
  | Some (Ignore reason) -> Printf.sprintf "ignores it (%s) because %S" rule reason
  | Some (Transition _) ->
      let target = Option.value (status_of (state_witness sym model b.post)) ~default:"?" in
      let commands =
        List.map
          (fun (c, args) ->
            F.string_of_emitted
              {
                command = c;
                args =
                  List.mapi (fun i (ty, z) -> (string_of_int i, S.read_value sym model ty z)) args;
              })
          b.args
      in
      Printf.sprintf "moves to %s (%s)%s" target rule
        (match commands with
        | [] -> " and emits nothing"
        | cs -> " and emits " ^ String.concat ", " cs)

(* The fields the two next states hold with different values, by name *)
let field_differences env model (bo : branch) (bn : branch) =
  let a = state_witness env.o model bo.post and b = state_witness env.n model bn.post in
  List.filter_map
    (fun (f, v) ->
      match List.assoc_opt f b with
      | Some w when w <> v ->
          Some (Printf.sprintf "%s = %s, not %s" f (F.string_of_value w) (F.string_of_value v))
      | Some _ | None -> None)
    a

type event_input = {
  event : string;
  params : S.params;
  param_tys : (string * ty) list;
  well_formed : Z3.Expr.expr;
}

let event_input env (s : signature) =
  let params =
    List.map
      (fun (p, ty) ->
        ( p,
          Z3.Expr.mk_const_s env.ctx
            (Printf.sprintf "%s#%s@%s" s.sig_name p (fresh_tag env "e"))
            (S.sort_of_ty env.o ty) ))
      s.sig_params
  in
  let well_formed =
    conj env
      (List.filter_map
         (fun (p, ty) ->
           let z = List.assoc p params in
           match ty with
           | TState _ -> Some (S.in_range env.o z)
           | TNamed _ -> S.typed_value env.o ty z
           | TInt | TBool | TString | TRef _ | TEnum _ | TSet _ | TMap _ -> None)
         s.sig_params)
  in
  { event = s.sig_name; params; param_tys = s.sig_params; well_formed }

let params_witness env model input =
  List.map
    (fun (p, ty) -> (p, S.read_value env.o model ty (List.assoc p input.params)))
    input.param_tys

let locate env ~(bo : branch) ~(bn : branch) =
  match (bn.rule, bo.rule) with
  | Some r, _ -> (New, line_of env.n_written r.id)
  | None, Some r -> (Old, line_of env.o_written r.id)
  | None, None -> (New, None)

let steps env input =
  let x = fresh env env.o "x" and y = fresh env env.n "y" in
  let context = basis env x @ [ maps env x y; input.well_formed ] in
  let bos = branches env env.o x input.params input.event
  and bns = branches env env.n y input.params input.event in
  let pairs =
    List.concat_map
      (fun bo ->
        List.filter_map
          (fun bn ->
            Option.map (fun c -> conj env [ bo.fires; bn.fires; c ]) (compatible env bo bn))
          bns)
      bos
  in
  let same = disj env pairs in
  let shown = shown_terms env.o x @ List.map snd input.params in
  let rec search blocked =
    match check env ~shown (context @ [ neg env same ] @ blocked) with
    | Unsat -> ()
    | Gave_up reason -> gave_up env (Printf.sprintf "the steps on %s" input.event) reason
    | Sat model -> (
        let fired bs = List.find_opt (fun b -> holds model b.fires) bs in
        match (fired bos, fired bns) with
        | Some bo, Some bn ->
            let witness = state_witness env.o model x @ params_witness env model input in
            let detail =
              match (bo.outcome, bn.outcome) with
              | Some (Transition _), Some (Transition _)
                when describe env.o model bo = describe env.n model bn -> (
                  match field_differences env model bo bn with
                  | [] -> "; the next states differ (through the map)"
                  | ds -> "; in the next state " ^ String.concat ", " ds)
              | (None | Some (Transition _ | Reject _ | Ignore _)), _ -> ""
            in
            let side, line = locate env ~bo ~bn in
            let ids =
              List.filter_map
                (fun (b : branch) -> Option.map (fun (r : rule) -> r.id) b.rule)
                [ bo; bn ]
            in
            add env
              (issue ~side ?line ~witness ?state:(status_of witness) ~event:input.event
                 F.EquivStepMismatch (distinct ids)
                 "on %s in %s (the witness), the old step %s, the new step %s%s" input.event
                 (Option.value (status_of witness) ~default:"the state")
                 (describe env.o model bo) (describe env.n model bn) detail);
            search (neg env (conj env [ bo.fires; bn.fires ]) :: blocked)
        | None, _ | _, None ->
            gave_up env
              (Printf.sprintf "the steps on %s" input.event)
              "no branch fired in the model")
  in
  search []
