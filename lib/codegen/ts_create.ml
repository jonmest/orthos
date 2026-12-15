open Ears.Ast
open Model.Ir
open Ts_syntax
open Ts_names
module L = Layout

let types ~mode ~(model : model) (initial : initial) =
  let init_type = model.domain ^ "Init" in
  let field (f, ty) = L.linef "readonly %s: %s;" (ts_field ~mode f) (ts_ty ~mode ty) in
  L.concat
    [
      L.text
        (Printf.sprintf
           {|/**
 * The field values a new %s is created with. Its status starts at
 * %S; Set and Map fields start empty%s.
 */|}
           model.entity_name initial.init_state
           (if model.enums = [] then "" else ", except maps keyed by an enum"));
      (match initial_inputs model with
      | [] -> L.linef "export type %s = Record<string, never>;" init_type
      | fs ->
          L.concat
            [
              L.linef "export type %s = {" init_type;
              L.indent ~by:2 (L.concat (List.map field fs));
              L.line "};";
            ]);
      L.blank;
      union_type (model.domain ^ "CreateResult")
        (List.map variant
           [
             Printf.sprintf "{ readonly ok: true; readonly state: %s }" (model.domain ^ "State");
             "{ readonly ok: false; readonly errors: readonly RestoreError[] }";
           ]);
      L.blank;
    ]

(* The initial state's field values *)
let initial_values ~mode ~(model : model) (initial : initial) =
  Printf.sprintf "tag: %S" initial.init_state
  :: List.map
       (fun (f, ty) ->
         let f = ts_field ~mode f in
         match ty with
         | TSet _ -> f ^ ": []"
         | TMap _ when starts_empty ty -> f ^ ": {}"
         | TMap _ | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ ->
             Printf.sprintf "%s: init.%s" f f)
       (fields_in model initial.init_state)

(* The assertion keeps [state] typed as the whole union: declared as
   [const state: T = ...] TypeScript would narrow it to the initial
   status, and an invariant comparing the status with another state would
   not compile (BUG-15) *)
let initial_state ~mode ~(model : model) (initial : initial) =
  let state_type = model.domain ^ "State" in
  let values = initial_values ~mode ~model initial in
  if has_payloads model then
    object_lit
      ~prefix:
        (Printf.sprintf "const state: %s = makeState<%s>(" state_type
           (string_lit initial.init_state))
      ~suffix:");" values
  else
    object_lit ~prefix:"const state = "
      ~suffix:(Printf.sprintf " as unknown as %s;" state_type)
      values

(* A branded value can be forged with a cast: its range is checked again *)
let range_check ~mode (f, ty) =
  match ty with
  | TNamed ({ named_range = Some _; _ } as n) ->
      push_error_if
        ~cond:(Printf.sprintf "!%s.of(init.%s).ok" n.named_name (ts_field ~mode f))
        ~item:
          (Printf.sprintf "{ kind: \"bad-field\", field: %s, expected: %s }" (string_lit f)
             (string_lit (describe_named n)))
  | TNamed { named_range = None; _ }
  | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TSet _ | TMap _ ->
      L.empty

let initial_check ~mode ~(model : model) (initial : initial) predicate =
  let expr = Ts_expr.emit_expr ~mode ~model ~params:[] predicate in
  let item = Printf.sprintf "{ kind: \"invariant\", rule: %s }" (string_lit initial_id) in
  if payload_reads model predicate <> [] then
    (* Narrowed to the initial state, whose payload it reads *)
    push_error_if
      ~cond:(Printf.sprintf "state.tag === %s && !(%s)" (string_lit initial.init_state) expr)
      ~item
  else push_error_unless ~expr ~item

(* [create]: the initial state from explicit field values, validated
   against the initial declaration and the invariants of its state *)
let create_fn ~mode ~(model : model) (initial : initial) =
  let result_type = model.domain ^ "CreateResult" in
  let checks =
    L.concat
      [
        initial_state ~mode ~model initial;
        L.blank;
        L.line "const errors: RestoreError[] = [];";
        L.concat (List.map (range_check ~mode) (initial_inputs model));
        (match initial.init_where with
        | Some predicate -> initial_check ~mode ~model initial predicate
        | None -> L.empty);
        L.linef "errors.push(...invariantErrors(state%s));" (context_arg model);
        L.blank;
        L.line "return errors.length === 0 ? { ok: true, state } : { ok: false, errors };";
      ]
  in
  let body =
    Ts_fns.contracted
      ~calls:(invariants_call_fns model || calls_fns model (Option.to_list initial.init_where))
      ~result_type
      ~broken:"(violation) => ({ ok: false, errors: [{ kind: \"contract\", violation }] })"
      checks
  in
  let name = Ts_identifiers.(parameter (read_by body)) in
  L.concat
    [
      L.text
        (Printf.sprintf
           {|/**
 * The initial state with the given field values, or an `invariant`
 * error for each condition they violate: %S for the initial
 * declaration, or an invariant that applies in %S.
 */|}
           initial_id initial.init_state);
      L.linef "export function create(%s: %sInit%s): %s {" (name "init") model.domain
        (context_param ~name model) result_type;
      L.indent ~by:2 body;
      L.line "}";
      L.blank;
    ]
