open Ears.Ast
open Model.Ir
open Ocaml_syntax
open Ocaml_payload
open Ocaml_expr
open Layout
module Plan = Ears.Migration_plan

(* --- Carrying values across a hop --- *)

let rec needs_conv = function
  | TInt | TBool | TString -> false
  | TState _ | TRef _ | TEnum _ | TNamed _ -> true
  | TSet t -> needs_conv t
  | TMap (k, v) -> needs_conv k || needs_conv v

(* The expression of the value [expr] of the older version, as a value of the newer one *)
let rec convert_carried ~old_prefix ~new_prefix ty expr =
  match ty with
  | TInt | TBool | TString -> expr
  (* The older version's value is a value of the base (see [Migration_chain.frozen]) *)
  | TNamed n -> wrap_named n (convert_carried ~old_prefix ~new_prefix n.named_base expr)
  | TEnum e ->
      Printf.sprintf "(Option.get (%s%s.of_name (%s%s.name %s)))" new_prefix e old_prefix e expr
  | TRef a ->
      let m = status_module a in
      Printf.sprintf "(Option.get (%s%s.of_name (%s%s.name %s)))" new_prefix m old_prefix m expr
  | TState _ ->
      Printf.sprintf "(Option.get (%sstatus_of_name (%sstatus_name %s)))" new_prefix old_prefix expr
  | TSet t ->
      if needs_conv t then
        Printf.sprintf "(List.map (fun __x -> %s) %s)"
          (convert_carried ~old_prefix ~new_prefix t "__x")
          expr
      else expr
  | TMap (TEnum e, v) ->
      let inner =
        Printf.sprintf "(%s%s.get %s (Option.get (%s%s.of_name (%s%s.name __k))))" old_prefix e expr
          old_prefix e new_prefix e
      in
      Printf.sprintf "(%s%s.make (fun __k -> %s))" new_prefix e
        (convert_carried ~old_prefix ~new_prefix v inner)
  | TMap (k, v) ->
      if needs_conv k || needs_conv v then
        Printf.sprintf "(List.map (fun (__k, __v) -> (%s, %s)) %s)"
          (convert_carried ~old_prefix ~new_prefix k "__k")
          (convert_carried ~old_prefix ~new_prefix v "__v")
          expr
      else expr

let empty_value = function
  | TSet _ | TMap _ -> "[]"
  | (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _) as ty ->
      invalid_arg ("Ocaml_migrations.empty_value: not a collection: " ^ string_of_ty ty)

(* --- The chain --- *)

let is_last ~migrations idx = idx = List.length migrations - 1

(* The module path the types of hop [idx]'s target are reached through: none for the current spec *)
let target_prefix ~migrations idx (h : Migration_chain.hop) =
  if is_last ~migrations idx then "" else Printf.sprintf "V%d." (Migration_chain.new_version h)

let target_type ~migrations idx h = target_prefix ~migrations idx h ^ "state"

let hop_uses_host host_methods h =
  List.exists
    (fun (m : Migration_chain.host_method) -> m.hop_old_version = Migration_chain.old_version h)
    host_methods

let tail_uses_host migrations idx =
  let host_methods = Migration_chain.host_methods migrations in
  List.exists (hop_uses_host host_methods) (List.filteri (fun i _ -> i >= idx) migrations)

(* --- Frozen versions --- *)

let frozen_module (h : Migration_chain.hop) =
  let v = Migration_chain.old_version h and old = h.old_model in
  concat
    [
      linef "(* Frozen version %d types for migrating persisted records *)" v;
      linef "module V%d = struct" v;
      indent ~by:2
        (concat
           [
             line "[@@@warning \"-41\"]";
             blank;
             Ocaml_restore.spec_module ~name:old.domain ~version:v
               ~hash:(Migration_chain.old_hash h);
             blank;
             Ocaml_types.status_type old.states;
             Ocaml_types.sub_and_enum_modules ~model:old;
             when_ (has_payloads old) (fun () -> Ocaml_types.payload_module ~model:old);
             Ocaml_types.state_record ~model:old;
             when_ (has_payloads old) (fun () -> Ocaml_types.status_of_payload ~model:old);
             Ocaml_restore.raw_module ~model:old;
             blank;
             line
               "let parse_raw (raw_state : Raw.t) (report : restore_error -> unit) : state option =";
             indent ~by:2 (Ocaml_restore.parse_raw_body ~model:old);
           ]);
      line "end";
      blank;
    ]

(* --- Host-computed values --- *)

let host_type ~migrations =
  let host_methods = Migration_chain.host_methods migrations in
  concat
    [
      line "type t = {";
      indent ~by:2
        (concat
           (List.map
              (fun (m : Migration_chain.host_method) ->
                let prefix =
                  match
                    List.find_index
                      (fun h -> Migration_chain.old_version h = m.hop_old_version)
                      migrations
                  with
                  | Some idx -> target_prefix ~migrations idx (List.nth migrations idx)
                  | None -> ""
                in
                linef "%s : V%d.state -> %s;" m.method_name m.hop_old_version
                  (ocaml_ty_in ~prefix m.field_ty))
              host_methods));
      line "}";
    ]

let host_module ~migrations =
  concat
    [
      line "(* Host-computed values required when migrating older persisted records *)";
      line "module Migration_host = struct";
      indent ~by:2 (host_type ~migrations);
      line "end";
      blank;
    ]

(* --- One hop --- *)

type hop_context = {
  hop : Migration_chain.hop;
  old_prefix : string;
  new_prefix : string;
  host_methods : Migration_chain.host_method list;
}

(* The value of a field in the record a clause builds *)
let field_value ctx (c : Plan.clause) (f, src) =
  let h = ctx.hop in
  let ty =
    match List.assoc_opt f h.new_model.fields with
    | Some t -> t
    | None -> invalid_arg ("Ocaml_migrations.field_value: unknown field " ^ f)
  in
  let rhs =
    match src with
    | Plan.Carried ->
        convert_carried ~old_prefix:ctx.old_prefix ~new_prefix:ctx.new_prefix ty
          (if is_payload_field h.old_model f then
             payload_read ~prefix:ctx.old_prefix ~model:h.old_model ~state:"state" f
           else Printf.sprintf "state.%s%s" ctx.old_prefix f)
    | Computed e ->
        to_slot ~model:h.old_model ~param_tys:[] (Some ty) e
          (emit_expr_with ~prefix:ctx.old_prefix
             ~param_var:(fun v -> v)
             ~model:h.old_model ~params:[] e)
    | Host _ -> "h_" ^ f
    | Empty -> empty_value ty
    | Unset ->
        invalid_arg (Printf.sprintf "Ocaml_migrations.field_value: unset field %s in %s" f c.id)
  in
  (f, rhs)

(* The fields of the record of the new version a clause builds *)
let record_fields ctx (c : Plan.clause) =
  let h = ctx.hop in
  let field_values = List.map (field_value ctx c) c.fields in
  if has_payloads h.new_model then
    Printf.sprintf "%spayload = %s" ctx.new_prefix
      (payload_variant ~prefix:ctx.new_prefix ~model:h.new_model c.target
         (List.filter (fun (f, _) -> is_payload_field h.new_model f) field_values))
    :: List.filter_map
         (fun (f, rhs) -> if is_payload_field h.new_model f then None else Some (f ^ " = " ^ rhs))
         field_values
  else
    Printf.sprintf "%sstatus = %s%s" ctx.new_prefix ctx.new_prefix c.target
    :: List.map (fun (f, rhs) -> f ^ " = " ^ rhs) field_values

(* A host-computed field: asked of the host, and checked against its [ensures] *)
let host_check ctx (c : Plan.clause) (f, p) =
  let meth =
    Migration_chain.method_for ctx.host_methods
      ~old_version:(Migration_chain.old_version ctx.hop)
      ~field:f
  in
  let holds =
    emit_expr_with ~prefix:ctx.old_prefix
      ~param_var:(fun _ -> "h_" ^ f)
      ~model:ctx.hop.old_model ~params:[ f ] p
  in
  concat
    [
      linef " let h_%s = host.Migration_host.%s state in" f meth;
      linef " if not (%s) then errors := Host_contract { field = %S; clause = %S } :: !errors;"
        holds f c.id;
    ]

let clause_body ctx (c : Plan.clause) =
  let hosts =
    List.filter_map
      (fun (f, src) ->
        match src with Plan.Host p -> Some (f, p) | Carried | Computed _ | Empty | Unset -> None)
      c.fields
  in
  let record = String.concat "; " (record_fields ctx c) in
  if hosts = [] then linef "Ok ({ %s }, %S)" record c.id
  else
    concat
      [
        line "(let errors = ref [] in";
        concat (List.map (host_check ctx c) hosts);
        line " if !errors <> [] then Error (List.rev !errors)";
        linef " else Ok ({ %s }, %S))" record c.id;
      ]

let rec clause_chain ctx = function
  | [] ->
      let old = ctx.hop.old_model in
      linef "Error [ Unknown_state (V%d.status_name %s) ]"
        (Migration_chain.old_version ctx.hop)
        (status_of ~prefix:ctx.old_prefix ~model:old "state")
  | (c : Plan.clause) :: rest -> (
      match c.guard with
      | None -> clause_body ctx c
      | Some g ->
          concat
            [
              linef "if %s then"
                (emit_expr_with ~prefix:ctx.old_prefix
                   ~param_var:(fun v -> v)
                   ~model:ctx.hop.old_model ~params:[] g);
              indent ~by:2 (clause_body ctx c);
              line "else";
              clause_chain ctx rest;
            ])

let step_function ~migrations idx (h : Migration_chain.hop) =
  let host_methods = Migration_chain.host_methods migrations in
  let ctx =
    {
      hop = h;
      old_prefix = Printf.sprintf "V%d." (Migration_chain.old_version h);
      new_prefix = target_prefix ~migrations idx h;
      host_methods;
    }
  in
  let v_old = Migration_chain.old_version h and v_new = Migration_chain.new_version h in
  concat
    [
      linef "let step_v%d_to_v%d (state : V%d.state)%s : (%s * string, restore_error list) result ="
        v_old v_new v_old
        (if hop_uses_host host_methods h then " (host : Migration_host.t)" else "")
        (target_type ~migrations idx h);
      indent ~by:2
        (concat
           [
             linef "match %s with" (status_of ~prefix:ctx.old_prefix ~model:h.old_model "state");
             concat
               (List.map
                  (fun s ->
                    concat
                      [
                        linef "| V%d.%s ->" v_old s;
                        indent ~by:4 (clause_chain ctx (Plan.clauses_of h.plan s));
                      ])
                  h.old_model.states);
           ]);
      blank;
    ]

(* --- The entry points --- *)

let migrate_function ~(model : model) ~migrations start_idx (h : Migration_chain.hop) =
  let v = Migration_chain.old_version h in
  let host_methods = Migration_chain.host_methods migrations in
  let tail = List.filteri (fun i _ -> i >= start_idx) migrations in
  let last_var = Printf.sprintf "s_%d" (List.length tail - 1) in
  let migrated =
    List.init (List.length tail) (fun i -> Printf.sprintf "c_%d" i) |> String.concat "; "
  in
  concat
    [
      linef "(* Migrate a version %d state to version %d and re-check invariants *)" v
        model.identity.version;
      linef "let migrate_from_v%d (old : V%d.state)%s%s : (Restored.t, restore_error list) result ="
        v v
        (if tail_uses_host migrations start_idx then " (host : Migration_host.t)" else "")
        (Ocaml_fns.context_param ~model ~reads:true ~calls:true);
      indent ~by:2
        (concat
           [
             line "let ( let* ) = Result.bind in";
             concat
               (List.mapi
                  (fun step_i (h' : Migration_chain.hop) ->
                    let prev = if step_i = 0 then "old" else Printf.sprintf "s_%d" (step_i - 1) in
                    linef "let* s_%d, c_%d = step_v%d_to_v%d %s%s in" step_i step_i
                      (Migration_chain.old_version h') (Migration_chain.new_version h') prev
                      (if hop_uses_host host_methods h' then " host" else ""))
                  tail);
             linef "let violations = invariant_errors %s%s in" last_var
               (Ocaml_fns.context_arg model);
             linef
               "if violations = [] then Ok { Restored.state = %s; migrated = [ %s ] } else Error \
                violations"
               last_var migrated;
           ]);
      blank;
    ]

let migrations ~(model : model) ~(migrations : Migration_chain.hop list) =
  concat
    [
      concat (List.map frozen_module migrations);
      when_ (Migration_chain.host_methods migrations <> []) (fun () -> host_module ~migrations);
      concat (List.mapi (step_function ~migrations) migrations);
      concat (List.mapi (migrate_function ~model ~migrations) migrations);
    ]
