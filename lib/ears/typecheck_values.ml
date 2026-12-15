(* Checks of constants, configuration values, predicates and pure functions. *)

open Ast
open Finding
open Suggest
open Vty
open Typecheck_env
open Infer

(* A constant or a configuration value is a scalar: Int, Bool, String or
   an enum *)
let check_scalar ctx scope ~what name ty =
  match ty with
  | TInt | TBool | TString | TEnum _ | TNamed _ -> ()
  | TRef r when not (Option.is_some (find_enum r ctx.spec)) ->
      error ctx scope UnknownType "unknown type %s of %s %s%s" r what name
        (suggest r (builtin_types @ List.map (fun d -> d.enum_name) ctx.spec.enums))
  | TState _ | TSet _ | TMap _ | TRef _ ->
      error ctx scope TypeMismatch
        "%s %s is %s, but it must be Int, Bool, String, an enum or a named type" what name
        (string_of_ty ty)

(* Constants and configuration values: each name is new and taken by no
   field, state or param (a use of it is replaced by its value, or reads
   the configuration), its type is a scalar, a constant's value is a
   closed expression of its type over the constants declared before it,
   and a configuration's [where] is Bool over the constants and
   configuration values *)
let check_constants ctx =
  let spec = ctx.spec in
  let names =
    List.map (fun c -> c.const_name) spec.consts @ List.map (fun c -> c.config_name) spec.configs
  in
  let line_of name =
    match (find_const name spec, find_config name spec) with
    | Some c, _ -> Some c.const_line
    | None, Some c -> Some c.config_line
    | None, None -> None
  in
  List.iter
    (fun n ->
      error ctx
        { top with line = line_of n }
        DuplicateDeclaration
        "%s is declared twice (constants and configuration values share one namespace)" n)
    (duplicates names);
  let event_params =
    List.concat_map
      (fun s -> List.map (fun (p, _) -> (p, "a param of event " ^ s.sig_name)) s.sig_params)
      spec.events
  in
  let predicate_params =
    List.concat_map
      (fun p ->
        if is_linked p.pred_name then []
        else List.map (fun (x, _) -> (x, "a param of predicate " ^ p.pred_name)) p.pred_params)
      spec.predicates
  in
  let fn_params =
    List.concat_map
      (fun f -> List.map (fun (x, _) -> (x, "a param of pure function " ^ f.fn_name)) f.fn_params)
      spec.fns
  in
  let taken =
    List.map (fun (f, _) -> (f, "a field")) spec.fields
    @ List.map (fun st -> (st, "a state")) spec.states
    @ event_params @ predicate_params @ fn_params
  in
  List.iter
    (fun n ->
      if not (is_linked n) then
        List.iter
          (fun (x, what) ->
            if x = n then
              error ctx
                { top with line = line_of n }
                DuplicateDeclaration
                "%s is both a constant or configuration value and %s; rename one of them" n what)
          taken)
    (List.sort_uniq String.compare names);
  let rec consts before = function
    | [] -> ()
    | c :: rest ->
        let scope =
          {
            top with
            line = Some c.const_line;
            closed = Some (Printf.sprintf "the value of constant %s" c.const_name);
            visible = before;
          }
        in
        check_scalar ctx scope ~what:"constant" c.const_name c.const_ty;
        let t = infer ctx scope c.const_value in
        let expected = vty_of_ty c.const_ty in
        if not (compatible expected t) then
          error ctx scope TypeMismatch "constant %s is %s, but `%s` is %s" c.const_name
            (string_of_vty expected) (string_of_expr c.const_value) (string_of_vty t)
        else
          (* The value is known: a range is checked here, once *)
          Option.iter
            (fun r ->
              match Typecheck_decls.constant_int spec c.const_value with
              | Some n when not (within r n) ->
                  error ctx scope TypeMismatch "constant %s is %s, but its value %d is outside %s"
                    c.const_name (string_of_ty c.const_ty) n (string_of_range r)
              | Some _ | None -> ())
            (range_of c.const_ty);
        consts (before @ [ c.const_name ]) rest
  in
  consts [] spec.consts;
  List.iter
    (fun c ->
      let scope =
        {
          top with
          line = Some c.config_line;
          closed = Some (Printf.sprintf "the where of configuration value %s" c.config_name);
          visible = names;
        }
      in
      check_scalar ctx scope ~what:"configuration value" c.config_name c.config_ty;
      Option.iter
        (check_bool ctx scope (Printf.sprintf "the where of configuration value %s" c.config_name))
        c.config_where)
    spec.configs

(* Each predicate's name is new, its params are typed scalars that shadow
   no field, and its body is Bool over the fields, its params and the
   predicates defined before it. A predicate linked from a definitions
   file reads no field, so its params may take any name. *)
let check_predicates ctx =
  let spec = ctx.spec in
  List.iter
    (fun p ->
      let scope =
        {
          top with
          line = Some p.pred_line;
          params = List.map (fun (x, t) -> (x, vty_of_ty t)) p.pred_params;
          callable = earlier_predicates spec p;
          defining = Some p.pred_name;
        }
      in
      if List.mem p.pred_name builtin_functions then
        error ctx scope DuplicateDeclaration "predicate %s has the name of a built-in function"
          p.pred_name;
      if List.exists (fun q -> q.pred_name = p.pred_name) scope.callable then
        error ctx scope DuplicateDeclaration "predicate %s is defined twice" p.pred_name;
      List.iter
        (fun x ->
          error ctx scope DuplicateDeclaration "predicate %s declares %s twice" p.pred_name x)
        (duplicates (List.map fst p.pred_params));
      List.iter
        (fun (x, t) ->
          if List.mem_assoc x spec.fields && not (is_linked p.pred_name) then
            error ctx scope DuplicateDeclaration
              "param %s of predicate %s shadows field %s; rename the param" x p.pred_name x;
          match t with
          | TInt | TBool | TString | TState _ | TEnum _ | TNamed _ -> ()
          | TRef r when Option.is_some (find_record r spec) -> ()
          | TSet _ | TMap _ | TRef _ ->
              error ctx scope TypeMismatch
                "param %s of predicate %s is %s, but predicate params are Int, Bool, String, \
                 State, an enum or a named type (read collections through the fields)"
                x p.pred_name (string_of_ty t))
        p.pred_params;
      check_bool ctx scope (Printf.sprintf "the body of predicate %s" p.pred_name) p.pred_body)
    spec.predicates

(* A range as a condition on [x]: ["0 <= x and x <= 100"] *)
let range_text x { lo; hi } =
  String.concat " and "
    (Option.to_list (Option.map (fun n -> Printf.sprintf "%d <= %s" n x) lo)
    @ Option.to_list (Option.map (fun n -> Printf.sprintf "%s <= %d" x n) hi))

(* Each pure function's name is new (calls of predicates, pure functions
   and built-ins share one namespace), its params are distinct scalars, its
   result an Int, a Bool or an enum, and each contract clause is Bool over
   its params ([result] too, in [ensures]), the constants and the
   predicates that read no field. A contract calls no pure function, so
   instantiating it at a call makes no new call: what keeps the checks
   decidable. *)
let check_fns ctx =
  let spec = ctx.spec in
  List.iter
    (fun n -> error ctx top DuplicateDeclaration "pure function %s is declared twice" n)
    (duplicates (List.map (fun f -> f.fn_name) spec.fns));
  let constants = List.map (fun c -> c.const_name) spec.consts in
  (* A predicate that calls a pure function, itself or through the
     predicates it calls, makes a call where it is inlined *)
  let rec calls_fn (p : predicate) =
    fn_calls spec p.pred_body <> []
    || List.exists
         (fun fn ->
           match find_predicate fn (earlier_predicates spec p) with
           | Some q -> calls_fn q
           | None -> false)
         (Unused_decls.expr_calls [] p.pred_body)
  in
  let field_free =
    List.filter (fun p -> predicate_fields spec p = [] && not (calls_fn p)) spec.predicates
  in
  List.iter
    (fun f ->
      let scope = { top with line = Some f.fn_line } in
      if List.mem f.fn_name builtin_functions then
        error ctx scope DuplicateDeclaration "pure function %s has the name of a built-in function"
          f.fn_name;
      if Option.is_some (find_predicate f.fn_name spec.predicates) then
        error ctx scope DuplicateDeclaration
          "%s is both a predicate and a pure function; rename one of them" f.fn_name;
      List.iter
        (fun x ->
          error ctx scope DuplicateDeclaration "pure function %s declares %s twice" f.fn_name x)
        (duplicates (List.map fst f.fn_params));
      List.iter
        (fun (x, t) ->
          if x = result_name then
            error ctx scope DuplicateDeclaration
              "param %s of pure function %s: `%s` names the returned value in its ensures; rename \
               the param"
              x f.fn_name x;
          match t with
          | TInt | TBool | TEnum _ -> ()
          | TNamed ({ named_range = Some r; _ } as n) ->
              error ctx scope TypeMismatch
                "param %s of pure function %s is %s, a range type, but a pure function takes Int, \
                 Bool or enum values: declare it Int and state the range in its requires (`%s`)"
                x f.fn_name (describe_named n) (range_text x r)
          | TRef r when not (List.mem r ctx.aliases) ->
              error ctx scope UnknownType "unknown type %s of param %s of pure function %s%s" r x
                f.fn_name
                (suggest r (builtin_types @ List.map (fun d -> d.enum_name) spec.enums))
          | TString | TState _ | TRef _ | TSet _ | TMap _ | TNamed _ ->
              error ctx scope TypeMismatch
                "param %s of pure function %s is %s, but a pure function takes Int, Bool or enum \
                 values: the calculations a contract can constrain"
                x f.fn_name (string_of_ty t))
        f.fn_params;
      (match f.fn_result with
      | TInt | TBool | TEnum _ -> ()
      | TNamed ({ named_range = Some r; _ } as n) ->
          error ctx scope TypeMismatch
            "pure function %s returns %s, a range type, but a pure function returns an Int, a Bool \
             or an enum: declare it Int and state the range in its ensures (`%s`)"
            f.fn_name (describe_named n) (range_text result_name r)
      | TRef r when not (List.mem r ctx.aliases) ->
          error ctx scope UnknownType "unknown result type %s of pure function %s%s" r f.fn_name
            (suggest r (builtin_types @ List.map (fun d -> d.enum_name) spec.enums))
      | TString | TState _ | TRef _ | TSet _ | TMap _ | TNamed _ ->
          error ctx scope TypeMismatch
            "pure function %s returns %s, but a pure function returns an Int, a Bool or an enum: a \
             calculation the spec can constrain with a contract"
            f.fn_name (string_of_ty f.fn_result));
      let clause_scope ~what ~result =
        let params =
          List.map (fun (x, t) -> (x, vty_of_ty t)) f.fn_params
          @ if result then [ (result_name, vty_of_ty f.fn_result) ] else []
        in
        {
          scope with
          params;
          callable = field_free;
          closed = Some (Printf.sprintf "the %s of %s" what f.fn_name);
          visible = List.map fst params @ constants;
          in_contract = true;
        }
      in
      List.iter
        (check_bool ctx
           (clause_scope ~what:"requires" ~result:false)
           (Printf.sprintf "a requires of %s" f.fn_name))
        f.fn_requires;
      List.iter
        (check_bool ctx
           (clause_scope ~what:"ensures" ~result:true)
           (Printf.sprintf "an ensures of %s" f.fn_name))
        f.fn_ensures)
    spec.fns
