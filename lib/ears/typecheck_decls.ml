(* Checks of the spec's declarations: types, enums, replies, obligations, payloads. *)

open Ast
open Finding
open Suggest
open Typecheck_env

(* Names an enum cannot take: the built-in types, and the names the
   generated cores give their own types *)
let reserved_type_names (spec : spec) =
  builtin_types @ [ "Command"; "Status"; spec.entity_name; spec.domain ]

(* Enum names are new, start with an upper-case letter like their values
   (OCaml and Rust require it), and each value is listed once *)
let check_enums ctx =
  let spec = ctx.spec in
  let names = List.map (fun d -> d.enum_name) spec.enums in
  List.iter
    (fun n -> error ctx top DuplicateDeclaration "enum %s is declared twice" n)
    (duplicates names);
  let capitalized s = s <> "" && Char.uppercase_ascii s.[0] = s.[0] && s.[0] <> '_' in
  List.iter
    (fun d ->
      let scope = { top with line = Some d.enum_line } in
      if List.mem d.enum_name ctx.aliases then
        error ctx scope DuplicateDeclaration
          "enum %s has the name of an import alias; %s::... would be ambiguous" d.enum_name
          d.enum_name;
      if List.mem d.enum_name (reserved_type_names spec) then
        error ctx scope DuplicateDeclaration
          "enum %s takes a name the language or the generated code uses" d.enum_name;
      List.iter
        (fun n ->
          if not (capitalized n) then
            error ctx scope DuplicateDeclaration "%s must start with an upper-case letter (enum %s)"
              n d.enum_name)
        (d.enum_name :: d.enum_values);
      List.iter
        (fun v -> error ctx scope DuplicateDeclaration "enum %s lists %s twice" d.enum_name v)
        (duplicates d.enum_values))
    spec.enums

(* Named types: each name is new (not a built-in type, an enum, an import
   alias or a name the generated code takes), starts with an upper-case
   letter (OCaml modules and Rust structs require it), and is declared
   once; its base is Int or String, and only an Int has a range, which is
   not empty *)
let check_types ctx =
  let spec = ctx.spec in
  List.iter
    (fun n -> error ctx top DuplicateDeclaration "type %s is declared twice" n)
    (duplicates (List.map (fun d -> d.type_named.named_name) spec.types));
  let capitalized s = s <> "" && Char.uppercase_ascii s.[0] = s.[0] && s.[0] <> '_' in
  List.iter
    (fun d ->
      let n = d.type_named in
      let name = n.named_name in
      let scope = { top with line = Some d.type_line } in
      if List.mem name ctx.aliases then
        error ctx scope DuplicateDeclaration
          "type %s has the name of an import alias; rename one of them" name;
      if Option.is_some (find_enum name spec) then
        error ctx scope DuplicateDeclaration "type %s has the name of an enum; rename one of them"
          name;
      if List.mem name (reserved_type_names spec) then
        error ctx scope DuplicateDeclaration
          "type %s takes a name the language or the generated code uses" name;
      if not (capitalized name) then
        error ctx scope DuplicateDeclaration "type %s must start with an upper-case letter" name;
      match (n.named_base, n.named_range) with
      | TInt, Some ({ lo = Some lo; hi = Some hi } as r) when lo > hi ->
          error ctx scope TypeMismatch "type %s has the empty range %s: no Int is in it" name
            (string_of_range r)
      | TInt, (Some _ | None) | TString, None -> ()
      | TString, Some r ->
          error ctx scope TypeMismatch
            "type %s is a String with a range (%s), but only an Int has one: declare type %s = \
             String"
            name (string_of_range r) name
      | ((TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _) as base), _ ->
          error ctx scope TypeMismatch
            "type %s is %s, but a named type is an Int or a String (an enum is already a type of \
             its own)"
            name (string_of_ty base))
    spec.types

(* The value of a closed Int expression over literals and the spec's
   constants, if it has one *)
let constant_int (spec : spec) e =
  let rec eval = function
    | IntLit n -> Some n
    | BinOp (Add, l, r) -> Option.bind (eval l) (fun a -> Option.map (fun b -> a + b) (eval r))
    | BinOp (Sub, l, r) -> Option.bind (eval l) (fun a -> Option.map (fun b -> a - b) (eval r))
    | Var _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
    | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
        None
  in
  eval (Elaborate.expr spec e)

(* [correlated by k]: [k] is a scalar field every state holds, and the
   command carries it in a payload field of the same name and type. (A
   reply that does not carry it back is lint's to report, with a path:
   [stale-reply].) *)
let check_correlation ctx scope (r : reply_decl) key =
  let spec = ctx.spec in
  match List.assoc_opt key spec.fields with
  | None ->
      error ctx scope UnknownName "command %s is correlated by %s, which is not a field of %s%s"
        r.request key spec.entity_name
        (suggest key (List.map fst spec.fields))
  | Some ty -> (
      if is_payload_field spec key then
        error ctx scope FieldOutOfState
          "command %s is correlated by %s, a field only some states hold: the key must exist in \
           every state, as an entity field"
          r.request key;
      (match ty with
      | TInt | TBool | TString | TEnum _ | TNamed _ -> ()
      | TState _ | TRef _ | TSet _ | TMap _ ->
          error ctx scope TypeMismatch
            "command %s is correlated by %s, of type %s: a key is an Int, a String, a Bool, an \
             enum or a named type"
            r.request key (string_of_ty ty));
      match find_signature r.request spec.commands with
      | None -> ()
      | Some s -> (
          match List.assoc_opt key s.sig_params with
          | Some ty' when ty' = ty -> ()
          | Some ty' ->
              error ctx scope SignatureMismatch
                "command %s is correlated by %s: its payload field %s is %s, but the field is %s"
                r.request key key (string_of_ty ty') (string_of_ty ty)
          | None ->
              error ctx scope SignatureMismatch
                "command %s is correlated by %s, so it must carry it: declare a payload field %s: \
                 %s (%s(%s))"
                r.request key key (string_of_ty ty) r.request
                (String.concat ", "
                   (List.map
                      (fun (p, t) -> p ^ ": " ^ string_of_ty t)
                      (s.sig_params @ [ (key, ty) ])))))

(* The events a command declares as its replies are declared events, each
   listed once *)
let check_replies ctx =
  let event_names = List.map (fun s -> s.sig_name) ctx.spec.events in
  List.iter
    (fun r ->
      let scope = { top with line = Some r.reply_line } in
      List.iter
        (fun e ->
          if not (List.mem e event_names) then
            error ctx scope UnknownName "command %s replies %s, which is not a declared event%s"
              r.request e (suggest e event_names))
        r.reply_events;
      List.iter
        (fun e ->
          error ctx scope DuplicateDeclaration "command %s lists reply %s twice" r.request e)
        (duplicates r.reply_events);
      Option.iter (check_correlation ctx scope r) r.correlation)
    ctx.spec.replies

(* A released resource is one some command acquires, and a command
   names each resource once *)
let check_obligations ctx =
  let acquired =
    List.concat_map
      (fun o ->
        List.filter_map
          (function Acquire r -> Some r | Release _ | Release_all _ -> None)
          o.effects)
      ctx.spec.obligations
  in
  List.iter
    (fun o ->
      let scope = { top with line = Some o.effect_line } in
      List.iter
        (function
          | Acquire _ -> ()
          | Release r | Release_all r ->
              if not (List.mem r acquired) then
                error ctx scope UnknownName "command %s releases %s, which no command acquires%s"
                  o.effect_command r (suggest r acquired))
        o.effects;
      List.iter
        (fun r ->
          error ctx scope DuplicateDeclaration "command %s names resource %s more than once"
            o.effect_command r)
        (duplicates (List.map resource_of_effect o.effects)))
    ctx.spec.obligations

(* A state's payload declares each field once, with a scalar type; a
   field is in the entity or in payloads, not both, and states that
   declare a field of the same name give it the same type (the checks
   treat it as one field that exists in those states) *)
let check_payloads ctx ~entity_fields =
  let spec = ctx.spec in
  List.iter
    (fun (state, fs) ->
      List.iter
        (fun f -> error ctx top DuplicateDeclaration "state %s declares field %s twice" state f)
        (duplicates (List.map fst fs));
      List.iter
        (fun (f, t) ->
          if f = state_field then
            error ctx top DuplicateDeclaration
              "%s is the implicit state field; remove it from state %s" f state
          else if List.mem_assoc f entity_fields then
            error ctx top DuplicateDeclaration
              "field %s is declared in entity %s and in state %s; a field is shared by every state \
               (entity) or exists only in some (states)"
              f spec.entity_name state
          else (
            (match List.assoc_opt f (payload_fields spec.payloads) with
            | Some first when first <> t ->
                error ctx top TypeMismatch
                  "field %s is %s in state %s but %s in state %s; a field declared in several \
                   states has one type"
                  f (string_of_ty t) state (string_of_ty first)
                  (List.hd (field_states spec f))
            | Some _ | None -> ());
            match t with
            | TInt | TBool | TString | TEnum _ | TNamed _ -> ()
            | TRef name when not (List.mem name ctx.aliases) -> ()
            | TState _ | TRef _ | TSet _ | TMap _ ->
                error ctx top TypeMismatch
                  "field %s of state %s is %s, but a state's fields are Int, Bool, String, an enum \
                   or a named type (declare collections in the entity)"
                  f state (string_of_ty t)))
        fs)
    spec.payloads

(* A range type is a scalar: lint bounds each value of it, which it
   cannot do for the elements of a collection *)
let check_records ctx =
  let spec = ctx.spec in
  let names = List.map (fun r -> r.record_name) spec.records in
  List.iter
    (fun n -> error ctx top DuplicateDeclaration "record %s is declared twice" n)
    (duplicates names);
  let capitalized s = s <> "" && Char.uppercase_ascii s.[0] = s.[0] && s.[0] <> '_' in
  List.iter
    (fun r ->
      let name = r.record_name in
      let scope = { top with line = Some r.record_line } in
      if List.mem name ctx.aliases then
        error ctx scope DuplicateDeclaration
          "record %s has the name of an import alias; rename one of them" name;
      if Option.is_some (find_enum name spec) then
        error ctx scope DuplicateDeclaration "record %s has the name of an enum; rename one of them"
          name;
      if Option.is_some (find_type name spec) then
        error ctx scope DuplicateDeclaration "record %s has the name of a type; rename one of them"
          name;
      if List.mem name (reserved_type_names spec) then
        error ctx scope DuplicateDeclaration
          "record %s takes a name the language or the generated code uses" name;
      if not (capitalized name) then
        error ctx scope DuplicateDeclaration "record %s must start with an upper-case letter" name;
      List.iter
        (fun dup -> error ctx scope DuplicateDeclaration "record %s lists field %s twice" name dup)
        (duplicates (List.map fst r.record_fields));
      List.iter
        (fun (f, t) ->
          match t with
          | TInt | TBool | TString | TEnum _ | TNamed _ -> ()
          | TState _ | TRef _ | TSet _ | TMap _ ->
              error ctx scope TypeMismatch
                "field %s of record %s is %s, but record fields are Int, Bool, String, an enum or \
                 a named type"
                f name (string_of_ty t))
        r.record_fields)
    spec.records

let in_collection ctx where t =
  match t with
  | TNamed ({ named_range = Some _; _ } as n) ->
      error ctx top TypeMismatch
        "%s in %s: %s has a range, so it is the type of a field, param, payload field, \
         configuration value or constant, not of a collection's elements, keys or values (lint \
         bounds each value of a range type, and cannot bound every element); use %s, or a named \
         type without a range"
        (string_of_ty t) where (describe_named n)
        (string_of_ty (erase t))
  | TRef name when Option.is_some (find_record name ctx.spec) ->
      error ctx top TypeMismatch
        "%s in %s: record types are desugared to flat fields and cannot be placed inside Set or Map"
        name where
  | TNamed { named_range = None; _ }
  | TInt | TBool | TString | TState _ | TEnum _ | TRef _ | TSet _ | TMap _ ->
      ()

let check_declarations ctx =
  let spec = ctx.spec in
  let enum_names = List.map (fun d -> d.enum_name) spec.enums in
  (* A total map (keyed by an enum) is an entity field of scalar values *)
  let rec check_ty ~field where = function
    | TInt | TBool | TString | TState _ | TEnum _ | TNamed _ -> ()
    | TSet t ->
        in_collection ctx where t;
        check_ty ~field:false where t
    | TMap (TEnum _, v) as t -> (
        if not field then
          error ctx top TypeMismatch
            "%s in %s: a map keyed by an enum is total, and may only be the type of an entity field"
            (string_of_ty t) where;
        in_collection ctx where v;
        match v with
        | TInt | TBool | TString | TEnum _ | TNamed _ -> ()
        | TState _ | TSet _ | TMap _ | TRef _ ->
            check_ty ~field:false where v;
            error ctx top TypeMismatch
              "%s in %s: the values of a map keyed by an enum are Int, Bool, String, an enum or a \
               named type"
              (string_of_ty t) where)
    | TMap (k, v) ->
        in_collection ctx where k;
        in_collection ctx where v;
        check_ty ~field:false where k;
        check_ty ~field:false where v
    | TRef name ->
        if (not (List.mem name ctx.aliases)) && Option.is_none (find_record name spec) then
          error ctx top UnknownType
            "unknown type %s in %s%s (a sub-machine type must be imported with `import \"...\" as \
             %s`, an enum declared with `enum %s { ... }`, a record with `record %s { ... }`, a \
             named type with `type %s = Int` or `type %s = String`)"
            name where
            (suggest name
               (builtin_types @ ctx.aliases @ enum_names
               @ List.map (fun d -> d.type_named.named_name) spec.types
               @ List.map (fun r -> r.record_name) spec.records))
            name name name name name
  in
  check_enums ctx;
  check_types ctx;
  check_records ctx;
  List.iter
    (fun a -> error ctx top DuplicateDeclaration "import alias %s is declared twice" a)
    (duplicates ctx.aliases);
  (* The parser puts the implicit state field first, and the payload
     fields last *)
  let declared_payload = payload_fields spec.payloads in
  let entity_fields =
    List.filteri
      (fun i _ -> i < List.length spec.fields - 1 - List.length declared_payload)
      (List.tl spec.fields)
  in
  if List.mem_assoc state_field entity_fields then
    error ctx top DuplicateDeclaration "%s is the implicit state field; remove it from entity %s"
      state_field spec.entity_name;
  List.iter
    (fun f ->
      if f <> state_field then error ctx top DuplicateDeclaration "field %s is declared twice" f)
    (duplicates (List.map fst entity_fields));
  List.iter
    (fun (f, t) -> check_ty ~field:true (Printf.sprintf "field %s" f) t)
    (entity_fields @ declared_payload);
  List.iter
    (fun s -> error ctx top DuplicateDeclaration "state %s is declared twice" s)
    (duplicates spec.states);
  check_payloads ctx ~entity_fields;
  let check_sigs what sigs =
    List.iter
      (fun n -> error ctx top DuplicateDeclaration "%s %s is declared twice" what n)
      (duplicates (List.map (fun s -> s.sig_name) sigs));
    List.iter
      (fun s ->
        List.iter
          (fun p -> error ctx top DuplicateDeclaration "%s %s declares %s twice" what s.sig_name p)
          (duplicates (List.map fst s.sig_params));
        List.iter
          (fun (p, t) -> check_ty ~field:false (Printf.sprintf "%s %s(%s)" what s.sig_name p) t)
          s.sig_params)
      sigs
  in
  check_sigs "event" spec.events;
  check_sigs "command" spec.commands;
  check_replies ctx;
  check_obligations ctx

let check_rule_ids ctx =
  List.iter
    (fun id ->
      let rules = List.filter (fun (r : rule) -> r.id = id) ctx.spec.rules in
      let lines = List.map (fun (r : rule) -> string_of_int r.line) rules in
      error ctx
        (rule_scope ctx (List.nth rules 1))
        DuplicateRuleId "rule ID %s is used by %d rules (lines %s)" id (List.length rules)
        (String.concat ", " lines))
    (duplicates (List.map (fun (r : rule) -> r.id) ctx.spec.rules))

(* A field role is about an Int field (FIND-07); the invariants of the
   others report a non-Int field themselves, a counter has none *)
let check_field_roles (ctx : ctx) =
  List.iter
    (fun d ->
      match d.role with
      | Counter -> (
          match Option.map erase (List.assoc_opt d.role_field ctx.spec.fields) with
          | Some TInt | None -> ()
          | Some ((TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _) as t)
            ->
              ctx.report
                ~ids:[ field_role_id d ]
                ~line:(Some d.role_line) TypeMismatch
                (Printf.sprintf "%s is declared a counter, but it is %s: a counter is an Int"
                   d.role_field (string_of_ty t)))
      | Money | At_most _ | At_least _ -> ())
    ctx.spec.field_roles
