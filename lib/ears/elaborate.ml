open Ast

(* A predicate with its body elaborated: it has no calls of predicates and
   no quantifiers, so substituting the arguments for its params is all a
   call needs. The type checker rules out capture: params and quantified
   variables shadow no field, and a caller's params shadow no field the
   body reads. *)
type definition = { params : string list; body : expr }

(* [constants] are the spec's constants, each with its elaborated value.
   The type checker rules out a param, a quantified variable or a field
   with a constant's name, so a [Var] that names a constant is one. *)
let rec rewrite (spec : spec) ~(constants : (string * expr) list)
    ~(definitions : (string * definition) list) ~(env : (string * expr) list) e =
  let go = rewrite spec ~constants ~definitions ~env in
  match e with
  | Var v -> (
      match List.assoc_opt v env with
      | Some arg -> arg
      | None -> ( match List.assoc_opt v constants with Some value -> value | None -> e))
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ -> e
  (* A quantifier over an enum is the conjunction (or disjunction) of its
     body at every value, in declaration order *)
  | Quant (q, v, enum, body) -> (
      let instances =
        List.map
          (fun value ->
            rewrite spec ~constants ~definitions ~env:((v, EnumLit (enum, value)) :: env) body)
          (enum_values spec enum)
      in
      let op = match q with All -> And | Any -> Or in
      match instances with
      | first :: rest -> List.fold_left (fun acc x -> BinOp (op, acc, x)) first rest
      | [] -> BoolLit (q = All))
  | BinOp (op, l, r) -> BinOp (op, go l, go r)
  | Not a -> Not (go a)
  | In (a, b) -> In (go a, go b)
  | Index (a, b) -> Index (go a, go b)
  | FieldAccess (b, f) -> FieldAccess (go b, f)
  | Call (fn, args) -> (
      let args = List.map go args in
      match List.assoc_opt fn definitions with
      | Some d ->
          rewrite spec ~constants:[] ~definitions:[] ~env:(List.combine d.params args) d.body
      | None -> Call (fn, args))

(* Each constant's value, elaborated with the constants before it *)
let constants (spec : spec) =
  List.fold_left
    (fun consts c ->
      consts
      @ [ (c.const_name, rewrite spec ~constants:consts ~definitions:[] ~env:[] c.const_value) ])
    [] spec.consts

(* Each predicate's body, elaborated with the predicates before it *)
let definitions (spec : spec) ~constants =
  List.fold_left
    (fun defs p ->
      defs
      @ [
          ( p.pred_name,
            {
              params = List.map fst p.pred_params;
              body = rewrite spec ~constants ~definitions:defs ~env:[] p.pred_body;
            } );
        ])
    [] spec.predicates

let rewriter spec =
  let constants = constants spec in
  rewrite spec ~constants ~definitions:(definitions spec ~constants) ~env:[]

let expr spec e = rewriter spec e

(* Expand `otherwise` reject/ignore rules into the complement of all
   preceding rules for the same event, in declaration order. *)
let expand_otherwise (rules : rule list) : rule list =
  let rec go seen = function
    | [] -> []
    | r :: rest -> (
        match r.kind with
        | EventDriven ({ event; guard; otherwise; _ } as ed) ->
            let prev = Option.value (List.assoc_opt event seen) ~default:[] in
            let eff_guard =
              if not otherwise then guard
              else
                let not_prev =
                  match List.rev prev with
                  | [] -> None
                  | [ g ] -> Some (Not g)
                  | g :: gs -> Some (Not (List.fold_left (fun acc x -> BinOp (Or, acc, x)) g gs))
                in
                match (guard, not_prev) with
                | None, None -> None
                | Some g, None -> Some g
                | None, Some np -> Some np
                | Some g, Some np -> Some (BinOp (And, g, np))
            in
            let recorded = Option.value eff_guard ~default:(BoolLit true) in
            let seen = (event, recorded :: prev) :: List.remove_assoc event seen in
            let r' =
              { r with kind = EventDriven { ed with guard = eff_guard; otherwise = false } }
            in
            r' :: go seen rest
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> r :: go seen rest)
  in
  go [] rules

(* --- Record desugaring (F-22) ---

   A record field `build: Build` is flattened to `<name>_<field>` across
   entity fields, state payloads, event params and command payloads so that
   Z3, all codegen targets and translation validation see ordinary
   decidable scalar fields. *)
let flat_record_field prefix field = prefix ^ "_" ^ field

let record_of_ty (spec : spec) = function
  | TRef name -> find_record name spec
  | TInt | TBool | TString | TState _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> None

let flatten_typed_list spec (xs : (string * ty) list) : (string * ty) list =
  List.concat_map
    (fun (name, t) ->
      match record_of_ty spec t with
      | None -> [ (name, t) ]
      | Some rd -> List.map (fun (f, ft) -> (flat_record_field name f, ft)) rd.record_fields)
    xs

let flatten_opt_params spec (decl_params : (string * ty) list) (xs : (string * ty option) list) =
  List.concat_map
    (fun ((name, t_opt), (_, decl_ty)) ->
      match record_of_ty spec decl_ty with
      | None -> [ (name, t_opt) ]
      | Some rd ->
          List.map
            (fun (f, ft) -> (flat_record_field name f, Option.map (fun _ -> ft) t_opt))
            rd.record_fields)
    (if List.length xs = List.length decl_params then List.combine xs decl_params
     else List.map (fun x -> (x, (fst x, TInt))) xs)

(* The record type of each name that holds a record, in [bindings] *)
let record_env spec bindings =
  List.filter_map
    (fun (name, t) -> Option.map (fun rd -> (name, rd)) (record_of_ty spec t))
    bindings

let record_of_expr spec env = function
  | Var v -> List.assoc_opt v env
  | ( IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
    | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e -> (
      match decode_record_lit e with Some (rname, _) -> find_record rname spec | None -> None)

let rec expand_expr spec env e =
  let go = expand_expr spec env in
  match e with
  | FieldAccess (base, f) -> (
      match record_of_expr spec env base with
      | Some _ -> project spec env base f
      | None -> FieldAccess (go base, f))
  | BinOp (((Eq | Neq) as op), l, r) -> (
      match (record_of_expr spec env l, record_of_expr spec env r) with
      | Some rd, _ | None, Some rd ->
          let eqs =
            List.map
              (fun (f, _) -> BinOp (Eq, project spec env l f, project spec env r f))
              rd.record_fields
          in
          let conj =
            match eqs with
            | first :: rest -> List.fold_left (fun acc x -> BinOp (And, acc, x)) first rest
            | [] -> BoolLit true
          in
          if op = Eq then conj else Not conj
      | None, None -> BinOp (op, go l, go r))
  | BinOp (op, l, r) -> BinOp (op, go l, go r)
  | Not a -> Not (go a)
  | In (a, b) -> In (go a, go b)
  | Index (a, b) -> Index (go a, go b)
  | Quant (q, v, en, body) -> Quant (q, v, en, go body)
  | Call (fn, args) -> Call (fn, List.map go args)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ -> e

(* The field [fname] of a record-valued expression, as an expression over the flattened fields *)
and project spec env target fname =
  match target with
  | Var v when List.mem_assoc v env -> Var (flat_record_field v fname)
  | ( Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
    | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as lit -> (
      match decode_record_lit lit with
      | Some (_, fields) -> (
          match List.assoc_opt fname fields with
          | Some rhs -> expand_expr spec env rhs
          | None -> FieldAccess (expand_expr spec env lit, fname))
      | None -> FieldAccess (expand_expr spec env lit, fname))

let expand_cmd_args spec env (ce : command_emit) =
  match find_signature ce.cmd_name spec.commands with
  | Some sig_ when List.length sig_.sig_params = List.length ce.cmd_args ->
      let args =
        List.concat_map
          (fun ((_, pty), arg) ->
            match record_of_ty spec pty with
            | None -> [ expand_expr spec env arg ]
            | Some rd -> List.map (fun (f, _) -> project spec env arg f) rd.record_fields)
          (List.combine sig_.sig_params ce.cmd_args)
      in
      { ce with cmd_args = args }
  | _ -> { ce with cmd_args = List.map (expand_expr spec env) ce.cmd_args }

let expand_updates spec ~field_env env updates =
  List.concat_map
    (fun (lhs, rhs) ->
      match String.index_opt lhs '.' with
      | Some i ->
          let rfield = String.sub lhs 0 i in
          let sub = String.sub lhs (i + 1) (String.length lhs - i - 1) in
          [ (flat_record_field rfield sub, expand_expr spec env rhs) ]
      | None -> (
          match List.assoc_opt lhs field_env with
          | Some rd ->
              List.map
                (fun (f, _) -> (flat_record_field lhs f, project spec env rhs f))
                rd.record_fields
          | None -> [ (lhs, expand_expr spec env rhs) ]))
    updates

let expand_rule spec ~field_env (r : rule) =
  match r.kind with
  | Ubiquitous u ->
      { r with kind = Ubiquitous { u with predicate = expand_expr spec field_env u.predicate } }
  | StateDriven sd ->
      { r with kind = StateDriven { sd with predicate = expand_expr spec field_env sd.predicate } }
  | StateForbidEmit _ | Temporal _ -> r
  | EventDriven ({ event; params; guard; outcome; _ } as ed) ->
      let decl_params =
        match find_signature event spec.events with Some s -> s.sig_params | None -> []
      in
      let env = record_env spec decl_params @ field_env in
      let outcome =
        match outcome with
        | Transition { target; updates; commands } ->
            Transition
              {
                target;
                updates = expand_updates spec ~field_env env updates;
                commands = List.map (expand_cmd_args spec env) commands;
              }
        | (Reject _ | Ignore _) as o -> o
      in
      {
        r with
        kind =
          EventDriven
            {
              ed with
              params = flatten_opt_params spec decl_params params;
              guard = Option.map (expand_expr spec env) guard;
              outcome;
            };
      }

let expand_records (spec : spec) : spec =
  if spec.records = [] then spec
  else
    let field_env = record_env spec spec.fields in
    {
      spec with
      records = [];
      fields = flatten_typed_list spec spec.fields;
      payloads = List.map (fun (st, fs) -> (st, flatten_typed_list spec fs)) spec.payloads;
      events =
        List.map (fun s -> { s with sig_params = flatten_typed_list spec s.sig_params }) spec.events;
      commands =
        List.map
          (fun s -> { s with sig_params = flatten_typed_list spec s.sig_params })
          spec.commands;
      initial =
        {
          spec.initial with
          init_where = Option.map (expand_expr spec field_env) spec.initial.init_where;
        };
      rules = List.map (expand_rule spec ~field_env) spec.rules;
    }

let spec (spec : spec) : spec =
  let mapped = map_spec ~expr:(rewriter spec) ~ty:Fun.id spec in
  let flat = expand_records mapped in
  { flat with rules = expand_otherwise flat.rules; predicates = []; consts = [] }
