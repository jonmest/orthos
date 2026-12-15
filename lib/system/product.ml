open Ears
open Ast
module S = System_ast

type component = { decl : S.component; spec : spec; copy_of : string option }

type t = {
  system : S.t;
  components : component list;
  base : spec;
  reserved : (string * string list) list;
}

(* --- Names --- *)

(* Component fields are [c.f]; the ghost terms use [#], which no field
   name has *)
let field c f = c ^ "." ^ f
let present c = c ^ "#present"
let key c = c ^ "#key"
let own_event c e = c ^ "." ^ e
let predicate c p = c ^ "." ^ p

(* The states of a spec are an enum named after its import alias, so that
   a rule compares [host.status == HostRelease::RollingOut]; a member's own
   enums and named types are qualified with the alias *)
let state_enum (c : component) = c.decl.spec_alias
let member_enum (c : component) e = c.decl.spec_alias ^ "." ^ e

let member_type (c : component) (n : named) =
  { n with named_name = c.decl.spec_alias ^ "." ^ n.named_name }

(* A member's pure functions are the product's, qualified with the alias:
   every member of a spec calls the same implementation *)
let member_fn (c : component) f = c.decl.spec_alias ^ "." ^ f
let name (c : component) = c.decl.name

(* A second instance of a population, for properties of two members, is
   a component of its own named [c'], which no declared name is *)
let instance_name pop i =
  if i <= 1 then pop else if i = 2 then pop ^ "'" else Printf.sprintf "%s'%d" pop i

let copy_name c = instance_name c 2

(* An instance's value of a per-member param: [x] for the population's
   first instance, [x'] for its second, [x'3] for its third *)
let instance_param ~pop ~inst x =
  x ^ String.sub inst (String.length pop) (String.length inst - String.length pop)

let origin (c : component) = Option.value c.copy_of ~default:(name c)
let find t name = List.find_opt (fun (c : component) -> c.decl.name = name) t.components

let component t name =
  match find t name with
  | Some c -> c
  | None ->
      invalid_arg
        ("Product.component: " ^ name
       ^ " is not a component; the type checker guarantees every component is declared")

let is_population (c : component) = S.is_population c.decl

let parent t (c : component) =
  Option.map (fun (p : S.parent) -> (component t p.parent_pop, p.via)) (S.parent_of c.decl)

let rec lineage t cname =
  cname
  :: (match parent t (component t cname) with Some (p, _) -> lineage t (name p) | None -> [])

let key_ty (c : component) = match c.decl.kind with Many { key; _ } -> Some key | One -> None

(* --- Member vocabulary in the product --- *)

let rec ty_of (c : component) = function
  | TState _ -> TEnum (state_enum c)
  | TEnum e -> TEnum (member_enum c e)
  | TSet t -> TSet (ty_of c t)
  | TMap (k, v) -> TMap (ty_of c k, ty_of c v)
  | TNamed n -> TNamed (member_type c n)
  | (TInt | TBool | TString | TRef _) as t -> t

(* A member's expression in the product: elaborated (its predicates and
   constants inlined), its fields and configuration values qualified with
   the component, its states and enum values those of the product's
   enums. [env] gives a value to a name first: an event's params, or
   fields whose values a creation sets. *)
let rename (c : component) ~env e =
  let spec = c.spec in
  map_expr
    (function
      | Var v -> (
          match List.assoc_opt v env with
          | Some z -> z
          | None ->
              if List.mem_assoc v spec.fields then Var (field (name c) v)
                (* every member of a population has the same configuration *)
              else if is_config spec v then Var (field (origin c) v)
              else if List.mem v spec.states then EnumLit (state_enum c, v)
              else Var v)
      | StateLit s -> EnumLit (state_enum c, s)
      | EnumLit (e, v) -> EnumLit (member_enum c e, v)
      | Call (fn, args) when is_fn spec fn -> Call (member_fn c fn, args)
      | ( IntLit _ | BoolLit _ | StringLit _ | QualState _ | Quant _ | BinOp _ | Not _ | In _
        | Index _ | FieldAccess _ | Call _ ) as e ->
          e)
    (Elaborate.expr spec e)

(* [c.status == S] *)
let in_state (c : component) s =
  BinOp (Eq, Var (field (name c) state_field), EnumLit (state_enum c, s))

(* The states of a member where its field exists; [None] when it exists
   in every state *)
let field_scope_of t product_field =
  match String.index_opt product_field '.' with
  | None -> None
  | Some i -> (
      let cname = String.sub product_field 0 i in
      let f = String.sub product_field (i + 1) (String.length product_field - i - 1) in
      match find t cname with
      | Some c -> Option.map (fun states -> (c, states)) (field_scope c.spec f)
      | None -> None)

(* The member events some system rule steps a member of [c] with: only
   system rules deliver them *)
let reserved_events (sys : S.t) cname =
  List.fold_left
    (fun acc (r : S.rule) ->
      List.fold_left
        (fun acc (a : S.action) ->
          let stepped =
            match a with
            | Create { pop; then_step = Some call; _ } when pop = cname -> [ call.call_event ]
            | Step { target = Singleton c | Instance (c, _); call } when c = cname ->
                [ call.call_event ]
            | Step_every { pop; call; _ } when pop = cname -> [ call.call_event ]
            | Create _ | Step { target = Singleton _ | Instance _; _ } | Step_every _ -> []
          in
          List.fold_left (fun acc e -> if List.mem e acc then acc else acc @ [ e ]) acc stepped)
        acc (S.effects_of r))
    [] sys.rules

let own_events t (c : component) =
  let reserved = Option.value (List.assoc_opt (name c) t.reserved) ~default:[] in
  List.filter (fun (s : signature) -> not (List.mem s.sig_name reserved)) c.spec.events

(* --- The product's declarations --- *)

let system_params (e : S.event) =
  List.map (fun (p : S.param) -> (p.param_name, p.param_ty)) e.ev_params

(* One component per member spec: its declarations are the product's once *)
let by_alias components =
  List.fold_left
    (fun acc (c : component) ->
      if List.exists (fun (c' : component) -> c'.decl.spec_alias = c.decl.spec_alias) acc then acc
      else acc @ [ c ])
    [] components

let enums components =
  List.concat_map
    (fun (c : component) ->
      { enum_name = state_enum c; enum_values = c.spec.states; enum_line = c.decl.comp_line }
      :: List.map (fun d -> { d with enum_name = member_enum c d.enum_name }) c.spec.enums)
    (by_alias components)

(* The members' named types, so that the checks assume their ranges *)
let types components =
  List.concat_map
    (fun (c : component) ->
      List.map (fun d -> { d with type_named = member_type c d.type_named }) c.spec.types)
    (by_alias components)

let fields (c : component) =
  (match c.decl.kind with
    | Many { key = k; _ } -> [ (present (name c), TBool); (key (name c), k) ]
    | One -> [])
  @ List.map
      (fun (f, ty) ->
        (field (name c) f, if f = state_field then TEnum (state_enum c) else ty_of c ty))
      c.spec.fields

let configs (c : component) =
  List.map
    (fun (cfg : config_decl) ->
      {
        cfg with
        config_name = field (name c) cfg.config_name;
        config_ty = ty_of c cfg.config_ty;
        config_where = Option.map (rename c ~env:[]) cfg.config_where;
      })
    c.spec.configs

(* A member's own predicates, callable as [x.p(...)]: elaborated, so the
   body calls nothing *)
let predicates (c : component) =
  List.filter_map
    (fun (p : predicate) ->
      if is_linked p.pred_name then None
      else
        let params = List.map fst p.pred_params in
        Some
          {
            p with
            pred_name = predicate (name c) p.pred_name;
            pred_params = List.map (fun (x, ty) -> (x, ty_of c ty)) p.pred_params;
            pred_body = rename c ~env:(List.map (fun x -> (x, Var x)) params) p.pred_body;
          })
    c.spec.predicates

(* A member spec's pure functions, under their qualified names, their
   contracts over their params and [result] *)
let fns components =
  List.concat_map
    (fun (c : component) ->
      List.map
        (fun (f : fn_decl) ->
          let env = List.map (fun x -> (x, Var x)) (result_name :: List.map fst f.fn_params) in
          {
            f with
            fn_name = member_fn c f.fn_name;
            fn_params = List.map (fun (x, ty) -> (x, ty_of c ty)) f.fn_params;
            fn_result = ty_of c f.fn_result;
            fn_requires = List.map (rename c ~env) f.fn_requires;
            fn_ensures = List.map (rename c ~env) f.fn_ensures;
          })
        c.spec.fns)
    (by_alias components)

let make (loaded : Load.t) =
  let sys = loaded.system in
  let components =
    List.filter_map
      (fun (d : S.component) ->
        Option.map
          (fun spec -> { decl = d; spec; copy_of = None })
          (List.assoc_opt d.spec_alias loaded.members))
      sys.components
  in
  let reserved =
    List.map (fun (c : component) -> (name c, reserved_events sys (name c))) components
  in
  (* The system's definitions files, linked as a spec links them *)
  let linked =
    Link.spec ~definitions:loaded.definitions
      {
        imports =
          List.filter
            (fun (i : import_decl) -> List.mem_assoc i.import_alias loaded.definitions)
            sys.imports;
        uses = [];
        domain = sys.name;
        version = 1;
        enums = [];
        types = [];
        records = [];
        consts = [];
        configs = [];
        entity_name = sys.name;
        states = [ "Running" ];
        payloads = [];
        initial = { init_state = "Running"; init_where = None; init_line = 0 };
        terminal = None;
        fields = [ (state_field, TState "State") ];
        events = [];
        commands = [];
        replies = [];
        obligations = [];
        at_least_once = [];
        timeout_events = [];
        waits_indefinitely = [];
        roles = [];
        field_labels = [];
        field_roles = [];
        event_param_labels = [];
        external_commands = [];
        predicates = [];
        fns = [];
        rules = [];
      }
  in
  let t0 = { system = sys; components; base = linked; reserved } in
  let events =
    List.map
      (fun (e : S.event) ->
        { sig_name = e.ev_name; sig_params = system_params e; sig_line = e.ev_line })
      sys.events
    @ List.concat_map
        (fun (c : component) ->
          List.map
            (fun (s : signature) ->
              {
                s with
                sig_name = own_event (name c) s.sig_name;
                sig_params = List.map (fun (p, ty) -> (p, ty_of c ty)) s.sig_params;
              })
            (own_events t0 c))
        components
  in
  {
    t0 with
    base =
      {
        linked with
        imports = [];
        enums = enums components;
        types = types components;
        configs = List.concat_map configs components;
        fields = linked.fields @ List.concat_map fields components;
        events;
        predicates = linked.predicates @ List.concat_map predicates components;
        fns = fns components;
      };
  }

(* --- More instances --- *)

type extra = { of_pop : string; index : int; parent : string option }

let extra_component t (x : extra) =
  let c = component t x.of_pop in
  let kind =
    match (c.decl.kind, x.parent) with
    | Many { key; parent = Some p }, Some parent ->
        S.Many { key; parent = Some { p with parent_pop = parent } }
    | ((Many { parent = Some _; _ } | Many { parent = None; _ } | One) as kind), _ -> kind
  in
  {
    c with
    decl = { c.decl with name = instance_name x.of_pop x.index; kind };
    copy_of = Some x.of_pop;
  }

(* A system event's params, with one more value per member for each extra
   instance of a population a param holds one value per member of *)
let extra_params t extras (s : signature) =
  match S.find_event t.system s.sig_name with
  | None -> s
  | Some e ->
      let more =
        List.concat_map
          (fun (p : S.param) ->
            match p.per with
            | Some pop ->
                List.filter_map
                  (fun (x : extra) ->
                    if x.of_pop = pop then
                      Some
                        ( instance_param ~pop ~inst:(instance_name pop x.index) p.param_name,
                          p.param_ty )
                    else None)
                  extras
            | None -> [])
          e.ev_params
      in
      { s with sig_params = s.sig_params @ more }

let with_instances t extras =
  let added = List.map (extra_component t) extras in
  let reserved =
    t.reserved
    @ List.map
        (fun c -> (name c, Option.value (List.assoc_opt (origin c) t.reserved) ~default:[]))
        added
  in
  let t' =
    {
      t with
      components =
        List.concat_map
          (fun c -> c :: List.filter (fun (k : component) -> k.copy_of = Some (name c)) added)
          t.components;
      reserved;
    }
  in
  let own_events =
    List.concat_map
      (fun c ->
        List.map
          (fun (s : signature) ->
            {
              s with
              sig_name = own_event (name c) s.sig_name;
              sig_params = List.map (fun (p, ty) -> (p, ty_of c ty)) s.sig_params;
            })
          (own_events t' c))
      added
  in
  {
    t' with
    base =
      {
        t.base with
        fields = t.base.fields @ List.concat_map fields added;
        events = List.map (extra_params t extras) t.base.events @ own_events;
        predicates = t.base.predicates @ List.concat_map predicates added;
      };
  }

(* A second instance of each copied population, whose parent is the
   parent's second instance when that is copied too *)
let with_copies t copied =
  with_instances t
    (List.filter_map
       (fun c ->
         if List.mem (name c) copied then
           Some
             {
               of_pop = name c;
               index = 2;
               parent =
                 Option.bind (parent t c) (fun (p, _) ->
                     if List.mem (name p) copied then Some (copy_name (name p)) else None);
             }
         else None)
       t.components)
