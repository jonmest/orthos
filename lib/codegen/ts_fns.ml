open Ears.Ast
open Model.Ir
open Ts_syntax
open Ts_names
module L = Layout

(* A spec's pure functions are calculations the shell implements: the
   core takes them as a [<Domain>Functions] object, the last parameter of
   [create], [restore] and [step]. Every call goes through a checked
   wrapper: arguments that break the function's requires, or a result
   that breaks its ensures, abandon the call with a [ContractViolation]
   naming the function, the clause and the arguments. [step] returns it
   as a [contract-violated] outcome with the state unchanged, [create]
   and [restore] as a [contract] error. *)

(* A contract clause over [args] (and [result]) *)
let emit_clause ~mode ~(model : model) (f : fn_decl) clause =
  Ts_expr.emit_expr_with ~mode
    ~param_var:(fun v -> if v = result_name then "result" else "args." ^ ts_field ~mode v)
    ~param_tys:(f.fn_params @ [ (result_name, f.fn_result) ])
    ~model
    ~params:(result_name :: List.map fst f.fn_params)
    clause

let signature ~mode (f : fn_decl) =
  Printf.sprintf "(%s) => %s"
    (String.concat ", "
       (List.map (fun (x, ty) -> Printf.sprintf "%s: %s" x (ts_ty ~mode ty)) f.fn_params))
    (ts_ty ~mode f.fn_result)

let interface_member ~mode (f : fn_decl) =
  L.concat
    [
      L.line "/**";
      L.concat (List.map (fun c -> L.linef " * requires `%s`" (string_of_expr c)) f.fn_requires);
      L.concat (List.map (fun c -> L.linef " * ensures `%s`" (string_of_expr c)) f.fn_ensures);
      L.line " */";
      L.linef "readonly %s: %s;" f.fn_name (signature ~mode f);
    ]

let args_record ~mode (f : fn_decl) =
  let field (x, ty) = Printf.sprintf " readonly %s: %s" (ts_field ~mode x) (ts_ty ~mode ty) in
  L.concat
    [
      L.linef "/** The arguments of a call of %s. */" f.fn_name;
      L.linef "export type %s = {%s };" (args_type f)
        (String.concat ";" (List.map field f.fn_params));
      L.blank;
    ]

let violation_variant ~mode (f : fn_decl) =
  L.text
    (Printf.sprintf
       {|  | {
      readonly fn: %s;
      readonly kind: "requires" | "ensures" | "pure";
      readonly clause: string;
      readonly args: %s;
      readonly result?: %s;
    }|}
       (string_lit f.fn_name) (args_type f) (ts_ty ~mode f.fn_result))

let types ~mode ~(model : model) =
  L.concat
    [
      L.text
        {|/**
 * The pure functions the spec calls: calculations the shell implements
 * and the core takes as given. Each must be deterministic and meet its
 * contract; the core checks the contract at every call.
 */|};
      L.linef "export interface %s {" (functions_type model);
      L.indent ~by:2 (L.concat (List.map (interface_member ~mode) model.fns));
      L.line "}";
      L.blank;
      L.concat (List.map (args_record ~mode) model.fns);
      L.text
        {|/**
 * A call that breaks a pure function's contract: arguments that break a
 * `requires` clause, a result that breaks an `ensures` clause, or (found
 * only by the contract checks) two results for the same arguments.
 */
export type ContractViolation =|};
      L.concat (List.map (violation_variant ~mode) model.fns);
      L.line ";";
      L.blank;
    ]

let positional ~mode ?(prefix = "") (f : fn_decl) =
  String.concat ", " (List.map (fun (x, _) -> prefix ^ ts_field ~mode x) f.fn_params)

let violation_fn ~mode ~model (f : fn_decl) =
  let name = string_lit f.fn_name in
  let clause kind ~returned c =
    block
      (L.linef "if (!(%s)) {" (emit_clause ~mode ~model f c))
      (L.linef "return { fn: %s, kind: \"%s\", clause: %s, args%s };" name kind
         (string_lit (string_of_expr c))
         returned)
  in
  L.concat
    [
      L.text
        (Printf.sprintf
           {|/**
 * The first clause of %s's contract a call breaks: a `requires` clause
 * its arguments break or, given its result, an `ensures` clause.
 */|}
           f.fn_name);
      L.linef "export function %s(args: %s, result?: %s): ContractViolation | undefined {"
        (violation_name f) (args_type f) (ts_ty ~mode f.fn_result);
      L.indent ~by:2
        (L.concat
           [
             L.concat (List.map (clause "requires" ~returned:"") f.fn_requires);
             L.line "if (result === undefined) return undefined;";
             L.concat (List.map (clause "ensures" ~returned:", result") f.fn_ensures);
             L.line "return undefined;";
           ]);
      L.line "}";
      L.blank;
    ]

(* The names a wrapper declares, kept apart from the function's parameters *)
let checked_fn ~mode ~model (f : fn_decl) =
  let param_names = List.map (fun (x, _) -> ts_field ~mode x) f.fn_params in
  let fresh base =
    let rec pick s = if List.mem s param_names then pick (s ^ "_") else s in
    pick base
  in
  let fns_var = fresh "fns" and args_var = fresh "args" in
  let pre_var = fresh "preViolation" and res_var = fresh "result" in
  let post_var = fresh "postViolation" in
  let params =
    String.concat ""
      (List.map
         (fun (x, ty) -> Printf.sprintf ", %s: %s" (ts_field ~mode x) (ts_ty ~mode ty))
         f.fn_params)
  in
  let breach var = L.linef "if (%s !== undefined) throw new ContractBreach(%s);" var var in
  L.concat
    [
      L.linef "/** %s through the shell's implementation, its contract checked. */" f.fn_name;
      L.linef "export function %s(%s: %s%s): %s {" (checked_name f) fns_var (functions_type model)
        params (ts_ty ~mode f.fn_result);
      L.indent ~by:2
        (L.concat
           [
             L.linef "const %s: %s = { %s };" args_var (args_type f) (positional ~mode f);
             L.linef "const %s = %s(%s);" pre_var (violation_name f) args_var;
             breach pre_var;
             L.blank;
             L.linef "const %s = %s.%s(%s);" res_var fns_var f.fn_name (positional ~mode f);
             L.linef "const %s = %s(%s, %s);" post_var (violation_name f) args_var res_var;
             breach post_var;
             L.blank;
             L.linef "return %s;" res_var;
           ]);
      L.line "}";
      L.blank;
    ]

let samples ~mode ~model (f : fn_decl) =
  let sample values =
    let field (x, _) v =
      Printf.sprintf "%s: %s" (ts_field ~mode x) (Ts_expr.emit_expr ~mode ~model ~params:[] v)
    in
    L.linef "{ %s }," (String.concat ", " (List.map2 field f.fn_params values))
  in
  L.concat
    [
      L.text
        (Printf.sprintf
           {|/**
 * Arguments to check an implementation of %s on: Z3-synthesized
 * boundary vectors that satisfy `requires`, plus small values, the
 * neighbours of the contract's literals, every Bool and enum value.
 */|}
           f.fn_name);
      L.linef "export const %s: readonly %s[] = [" (samples_name f) (args_type f);
      L.indent ~by:2 (L.concat (List.map sample (Fn_samples.for_fn model f)));
      L.line "];";
      L.blank;
    ]

let check_fn ~mode ~(model : model) (f : fn_decl) =
  let name = string_lit f.fn_name in
  L.concat
    [
      L.text
        (Printf.sprintf
           {|/**
 * Checks an implementation of %s against its contract: on every sample
 * whose arguments meet the `requires`, the result meets the `ensures`, and
 * a second call gives the same result. The violations found, none when
 * it passes.
 */
export function %s(
  impl: %s[%s],
  samples: readonly %s[] = %s
): ContractViolation[] {
  const violations: ContractViolation[] = [];

  for (const args of samples) {
    if (%s(args) !== undefined) continue;
    const result = impl(%s);
    const wrong = %s(args, result);
    if (wrong !== undefined) {
      violations.push(wrong);
    } else if (impl(%s) !== result) {
      violations.push({ fn: %s, kind: "pure", clause: "the same arguments give the same result", args, result });
    }
  }

  return violations;
}
|}
           f.fn_name (check_name f) (functions_type model) name (args_type f) (samples_name f)
           (violation_name f)
           (positional ~mode ~prefix:"args." f)
           (violation_name f)
           (positional ~mode ~prefix:"args." f)
           name);
      L.blank;
    ]

let functions ~mode ~(model : model) =
  let per_fn f =
    L.concat
      [
        violation_fn ~mode ~model f;
        checked_fn ~mode ~model f;
        samples ~mode ~model f;
        check_fn ~mode ~model f;
      ]
  in
  L.concat [ L.text Runtime.ts_contracts; L.blank; L.concat (List.map per_fn model.fns) ]

(* [body], run by [withContracts] when [calls] says it calls a pure
   function: [broken] is the TS function of the violation that is the
   result when a call breaks a contract *)
let contracted ~calls ~result_type ~broken body =
  if not calls then body
  else
    L.concat
      [
        L.linef "return withContracts<%s>(() => {" result_type;
        L.indent ~by:2 body;
        L.linef "}, %s);" broken;
      ]
