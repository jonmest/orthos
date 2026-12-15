open Ears.Ast
open Model.Ir
open Ts_syntax
open Ts_names
module L = Layout

(* The error vocabulary of [create] and [restore] (PERSIST-01 section 4),
   and the check of the invariants that apply in a state, in rule order *)

let restore_error_type ~has_migrations ~(model : model) =
  let variants =
    [
      {|{ readonly kind: "unknown-version"; readonly version: unknown }|};
      {|{ readonly kind: "hash-mismatch"; readonly version: number; readonly hash: string }|};
      {|{ readonly kind: "unknown-state"; readonly tag: unknown }|};
      {|{ readonly kind: "bad-field"; readonly field: string; readonly expected: string }|};
      {|{ readonly kind: "missing-field"; readonly field: string }|};
      {|{ readonly kind: "invariant"; readonly rule: string }|};
    ]
    @ (if has_migrations then
         [ {|{ readonly kind: "host-contract"; readonly field: string; readonly clause: string }|} ]
       else [])
    @
    if has_fns model then
      [ {|{ readonly kind: "contract"; readonly violation: ContractViolation }|} ]
    else []
  in
  L.concat
    [
      L.text
        (Printf.sprintf
           {|/**
 * Why `create` or `restore` refuses a state. `field` is a path in the
 * persisted record, such as "state.status" ("" for the record itself);
 * `rule` is the ID of a violated invariant, or %S for the initial
 * declaration.
 */|}
           initial_id);
      union_type "RestoreError" (List.map variant variants);
      L.blank;
    ]

(* One invariant's check. The status is read through a [string] in
   [invariant_errors], so that a test does not narrow [state] for an
   invariant that compares the status with another state. *)
let invariant_check ~mode ~model inv =
  let holds = Ts_expr.emit_expr ~mode ~model ~params:[] inv.inv_predicate in
  let item = Printf.sprintf "{ kind: \"invariant\", rule: %s }" (string_lit inv.inv_rule_id) in
  match inv.inv_state with
  | None -> push_error_unless ~expr:holds ~item
  | Some s when payload_reads model inv.inv_predicate <> [] ->
      (* Narrowed to the state, whose payload the invariant reads *)
      push_error_if ~cond:(Printf.sprintf "state.tag === %s && !(%s)" (string_lit s) holds) ~item
  | Some s -> push_error_if ~cond:(Printf.sprintf "tag === %s && !(%s)" (string_lit s) holds) ~item

let invariant_errors_fn ~mode ~(model : model) =
  let doc =
    if invariants_call_fns model then
      L.text
        {|/**
 * The invariants the state violates, in rule order, or the contract a
 * call they make breaks.
 */|}
    else L.line "/** The invariants the state violates, in rule order. */"
  in
  let has_invariants = model.invariants <> [] in
  let invariants = L.concat (List.map (invariant_check ~mode ~model) model.invariants) in
  let checks =
    L.concat
      [
        L.line "const errors: RestoreError[] = [];";
        L.when_
          Ts_identifiers.(mem (read_by invariants) "tag")
          (fun () -> L.line "const tag: string = state.tag;");
        L.when_ has_invariants (fun () -> L.blank);
        invariants;
        L.when_ has_invariants (fun () -> L.blank);
        L.line "return errors;";
      ]
  in
  let body =
    Ts_fns.contracted ~calls:(invariants_call_fns model) ~result_type:"RestoreError[]"
      ~broken:"(violation) => [{ kind: \"contract\", violation }]" checks
  in
  let name = Ts_identifiers.(parameter (read_by body)) in
  L.concat
    [
      doc;
      L.linef "export function invariantErrors(%s: %s%s): RestoreError[] {" (name "state")
        (state_type model) (context_param ~name model);
      L.indent ~by:2 body;
      L.line "}";
      L.blank;
    ]
