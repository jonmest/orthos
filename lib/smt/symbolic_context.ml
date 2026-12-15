open Ears.Ast

(* An enum is a Z3 enumeration sort, so every term of it is one of the
   declared values: no range axioms are needed *)
type enum_sort = { sort : Z3.Sort.sort; values : (string * Z3.Expr.expr) list }

(* The Z3 names of the constants a spec owns alone. A spec on its own owns
   none: every name is plain. Of a pair of specs in one context, each owns
   the fields and event params the other lacks or types differently, and
   its step's event choice; those names carry its [prefix], and every
   other name is shared, so the two specs read the same constant. *)
type names = {
  prefix : string;
  own_fields : string list;
  own_params : (string * string) list;  (** (event, param) *)
}

type t = {
  ctx : Z3.context;
  spec : spec;
  imported_specs : (string * spec) list;
  enums : (string * enum_sort) list;
  numbering : string list;
      (** state index -> state name: the spec's states or, in a pair, the states of both specs, so
          that a state has one index in both *)
  names : names;
  resources : string list;
      (** the resources whose held units every state counts (a ghost counter each), for the
          obligation checks; none otherwise *)
  effects : string -> resource_effect list;  (** what a command does to the counted resources *)
  monitors : (string * pattern) list;
      (** the temporal rules whose monitor every state keeps (a ghost Bool each), for the temporal
          checks; none otherwise *)
  correlations : correlation list;
      (** the correlated commands whose attempts every state tracks (ghost terms), for the
          stale-reply check; none otherwise *)
  config_changes : (string * expr) list;
      (** in a pair, the configuration values a migration changes, each with what this side's value
          also satisfies *)
  fns : (string * fn_term) list;
      (** the spec's pure functions, by name, as uninterpreted functions *)
  contract_fns : fn_term list;
      (** every pure function of the context, the other side's of a pair too: those whose calls
          {!contracts} instantiates the contract of *)
}

(* A pure function as an uninterpreted Z3 function, and its contract over
   [formals], fresh constants that stand for its params: [requires =>
   ensures], where [result] is the application to the formals. A call is
   the application to its arguments, and the contract's instance there is
   the contract with the arguments for the formals. *)
and fn_term = { decl : Z3.FuncDecl.func_decl; formals : Z3.Expr.expr list; contract : Z3.Expr.expr }

and correlation = {
  command : string;
  key : string;
  key_ty : ty;
  key_position : int;  (** of the key in the command's payload *)
  answers : (string * string option) list;
      (** each reply event, and the param it carries the key in *)
}

let correlations_of (spec : spec) =
  List.filter_map
    (fun ((r : reply_decl), key) ->
      match (List.assoc_opt key spec.fields, find_signature r.request spec.commands) with
      | Some key_ty, Some s -> (
          let rec index i = function
            | [] -> None
            | (p, _) :: rest -> if p = key then Some i else index (i + 1) rest
          in
          match index 0 s.sig_params with
          | Some key_position ->
              Some
                {
                  command = r.request;
                  key;
                  key_ty;
                  key_position;
                  answers =
                    List.map
                      (fun reply -> (reply, correlation_param spec ~key ~reply))
                      r.reply_events;
                }
          | None -> None)
      | Some _, None | None, _ -> None)
    (correlated spec)

let mk_context () = Z3.mk_context [ ("unsat_core", "true") ]

(* Constants are qualified, so two enums may share a value name *)
let enum_sort ctx ~prefix (d : enum_decl) =
  let sort =
    Z3.Enumeration.mk_sort_s ctx (prefix ^ d.enum_name)
      (List.map (fun v -> prefix ^ d.enum_name ^ "::" ^ v) d.enum_values)
  in
  (d.enum_name, { sort; values = List.combine d.enum_values (Z3.Enumeration.get_consts sort) })

(* Without its pure functions, which {!create} adds once expressions can
   be lowered *)
let create_without_fns ?(imported_specs = []) ?(obligations = false) ?(temporal = false)
    ?(correlation = false) spec =
  let spec = Ears.Elaborate.spec spec in
  let ctx = mk_context () in
  {
    ctx;
    spec;
    imported_specs;
    enums = List.map (enum_sort ctx ~prefix:"") spec.enums;
    numbering = spec.states;
    names = { prefix = ""; own_fields = []; own_params = [] };
    resources = (if obligations then resources spec else []);
    effects = effects_of spec;
    monitors = (if temporal then temporal_rules spec else []);
    correlations = (if correlation then correlations_of spec else []);
    config_changes = [];
    fns = [];
    contract_fns = [];
  }

let event_params (spec : spec) =
  List.concat_map
    (fun s -> List.map (fun (p, ty) -> ((s.sig_name, p), ty)) s.sig_params)
    spec.events

(* What [spec] owns alone, next to [other] *)
let names_against ~prefix (spec : spec) (other : spec) =
  let same_ty = same_representation spec other in
  let owned declared other_declared =
    List.filter_map
      (fun (key, ty) ->
        match List.assoc_opt key other_declared with
        | Some ty' when same_ty ty ty' -> None
        | Some _ | None -> Some key)
      declared
  in
  let configs (s : spec) = List.map (fun c -> (c.config_name, c.config_ty)) s.configs in
  {
    prefix;
    own_fields = owned (spec.fields @ configs spec) (other.fields @ configs other);
    own_params = owned (event_params spec) (event_params other);
  }

let create_pair_without_fns ?(old_imports = []) ?(new_imports = []) ?(obligations = false)
    ?(config_changes = []) old_spec new_spec =
  let old_spec = Ears.Elaborate.spec old_spec and new_spec = Ears.Elaborate.spec new_spec in
  let ctx = mk_context () in
  let shared_enums =
    List.filter_map
      (fun d ->
        if enum_alike old_spec new_spec d.enum_name then Some (enum_sort ctx ~prefix:"" d) else None)
      old_spec.enums
  in
  let numbering =
    old_spec.states @ List.filter (fun s -> not (List.mem s old_spec.states)) new_spec.states
  in
  (* Both count the new spec's resources, by the effects it declares *)
  let effects command =
    match find_signature command new_spec.commands with
    | Some _ -> effects_of new_spec command
    | None -> effects_of old_spec command
  in
  let make (spec : spec) ~other ~changes imported_specs prefix =
    let enums =
      List.map
        (fun d ->
          match List.assoc_opt d.enum_name shared_enums with
          | Some sort -> (d.enum_name, sort)
          | None -> enum_sort ctx ~prefix d)
        spec.enums
    in
    {
      ctx;
      spec;
      imported_specs;
      enums;
      numbering;
      names =
        (* A changed configuration value is each side's own *)
        (let names = names_against ~prefix spec other in
         {
           names with
           own_fields =
             names.own_fields
             @ List.map fst (List.filter (fun (c, _) -> not (List.mem c names.own_fields)) changes);
         });
      resources = (if obligations then resources new_spec else []);
      effects;
      monitors = [];
      correlations = [];
      config_changes = changes;
      fns = [];
      contract_fns = [];
    }
  in
  ( make old_spec ~other:new_spec
      ~changes:
        (List.map (fun (c, before, _) -> (c, Ears.Elaborate.expr old_spec before)) config_changes)
      old_imports "old.",
    make new_spec ~other:old_spec
      ~changes:
        (List.map (fun (c, _, after) -> (c, Ears.Elaborate.expr new_spec after)) config_changes)
      new_imports "new." )

let context t = t.ctx
let spec t = t.spec
let shares_field t name = not (List.mem name t.names.own_fields)
let own_symbol t name = t.names.prefix ^ name

let param_symbol t ~event param =
  let name = event ^ "#" ^ param in
  if List.mem (event, param) t.names.own_params then own_symbol t name else name

let enum_sort t name =
  match List.assoc_opt name t.enums with
  | Some e -> e
  | None ->
      invalid_arg
        ("Symbolic.enum_sort: " ^ name
       ^ " is not declared; the type checker guarantees every enum is declared")

let enum_value t name value =
  match List.assoc_opt value (enum_sort t name).values with
  | Some z -> z
  | None ->
      invalid_arg
        (Printf.sprintf
           "Symbolic.enum_value: %s::%s is not declared; the type checker guarantees every enum \
            value is declared"
           name value)

let rec sort_of_ty t = function
  | TNamed n -> sort_of_ty t n.named_base
  | TEnum e -> (enum_sort t e).sort
  | TInt | TState _ -> Z3.Arithmetic.Integer.mk_sort t.ctx
  | TBool -> Z3.Boolean.mk_sort t.ctx
  | TString | TRef _ -> Z3.Seq.mk_string_sort t.ctx
  | TSet et -> Z3.Z3Array.mk_sort t.ctx (sort_of_ty t et) (Z3.Boolean.mk_sort t.ctx)
  | TMap (kt, vt) -> Z3.Z3Array.mk_sort t.ctx (sort_of_ty t kt) (sort_of_ty t vt)

let enum_values t name = List.map snd (enum_sort t name).values
let int t n = Z3.Arithmetic.Integer.mk_numeral_i t.ctx n

let index_of name names =
  let rec go i = function
    | [] -> None
    | x :: rest -> if x = name then Some i else go (i + 1) rest
  in
  go 0 names

let state_value t name =
  match index_of name t.numbering with
  | Some i -> int t i
  | None ->
      invalid_arg
        ("Symbolic.state_value: " ^ name
       ^ " is not a state; the type checker guarantees every state is declared")

(* A sub-machine state is its index in the imported spec. Without the
   imported spec (unit tests of a single file) any distinct number will do. *)
let qual_state_value t alias name =
  match List.assoc_opt alias t.imported_specs with
  | Some imported -> (
      match index_of name imported.states with
      | Some i -> int t i
      | None ->
          invalid_arg
            (Printf.sprintf
               "Symbolic.qual_state_value: %s::%s is not declared; the type checker guarantees \
                every sub-machine state is declared"
               alias name))
  | None -> int t (Hashtbl.hash (alias ^ "::" ^ name) mod 10000)

(* The status a sub-machine map holds for a key it does not contain: no
   state index, so it equals no state, as in the generated code *)
let absent_status t = int t (-1)
