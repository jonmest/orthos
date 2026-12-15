open Ears.Ast
open Model.Ir
open Rust_syntax
open Rust_config

let functions_trait (model : model) = model.domain ^ "Functions"
let args_struct (f : fn_decl) = Names.upper_camel f.fn_name ^ "Args"

(* A spec's pure functions are calculations the shell implements: the core takes them as a
   [&dyn <Domain>Functions], the last parameter of [create], [restore] and [step]. Every call
   goes through [Checked], which checks the function's contract: the first call that breaks it is
   kept, and the call returns a stand-in value so that the expression can finish; the caller then
   discards everything computed and reports the [ContractViolation] instead: [step] as a
   [ContractViolated] outcome with the state unchanged, [create] and [restore] as a [Contract]
   error. *)

(* The extra parameter of a function that takes the pure functions, named
   [_fns] where the body does not call them; nothing for a spec without
   any *)
let fns_param ~(model : model) ~calls =
  if has_fns model then
    Printf.sprintf ", %s: &dyn %s" (if calls then "fns" else "_fns") (functions_trait model)
  else ""

let fns_arg (model : model) = if has_fns model then ", fns" else ""

(* The extra parameters of a function that reads the configuration or
   calls the pure functions, and the matching arguments *)
let context_param ~model ~reads ~calls = config_param ~model ~reads ^ fns_param ~model ~calls
let context_arg model = config_arg model ^ fns_arg model

(* The value a call whose arguments break the requires returns: it is
   never used, as the violation abandons the evaluation *)
let stand_in = function
  | TInt -> "0"
  | TBool -> "false"
  | TEnum e | TRef e -> e ^ "::ALL[0]"
  | TString | TState _ | TSet _ | TMap _ | TNamed _ ->
      invalid_arg "Rust.stand_in: not a pure function's result type"

let typed_params (f : fn_decl) =
  String.concat ", " (List.map (fun (x, ty) -> Printf.sprintf "%s: %s" x (rust_ty ty)) f.fn_params)

let param_names (f : fn_decl) = String.concat ", " (List.map fst f.fn_params)

let trait_declaration (model : model) =
  let signature (f : fn_decl) =
    Layout.concat
      (List.map (fun c -> Layout.linef "/// requires `%s`" (string_of_expr c)) f.fn_requires
      @ List.map (fun c -> Layout.linef "/// ensures `%s`" (string_of_expr c)) f.fn_ensures
      @ [ Layout.linef "fn %s(&self, %s) -> %s;" f.fn_name (typed_params f) (rust_ty f.fn_result) ]
      )
  in
  Layout.concat
    [
      docs
        [
          "The pure functions the spec calls: calculations the shell implements";
          "and the core takes as given. Each must be deterministic and meet its";
          "contract; the core checks the contract at every call.";
        ];
      braces
        (Printf.sprintf "pub trait %s {" (functions_trait model))
        (Layout.concat (List.map signature model.fns));
      Layout.blank;
    ]

let args_declaration (f : fn_decl) =
  Layout.concat
    [
      docs [ Printf.sprintf "The arguments of a call of `%s`." f.fn_name ];
      Layout.line "#[derive(Debug, Clone, Copy, PartialEq, Eq)]";
      braces
        (Printf.sprintf "pub struct %s {" (args_struct f))
        (Layout.concat
           (List.map (fun (x, ty) -> Layout.linef "pub %s: %s," x (rust_ty ty)) f.fn_params));
      Layout.blank;
    ]

let violation_declaration (model : model) =
  Layout.concat
    [
      Layout.text Runtime.rust_contract_clause;
      Layout.blank;
      docs [ "A call that breaks a pure function's contract." ];
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces "pub enum ContractViolation {"
        (Layout.concat
           (List.map
              (fun (f : fn_decl) ->
                Layout.linef "%s { clause: ContractClause, args: %s, result: Option<%s> },"
                  (Names.upper_camel f.fn_name) (args_struct f) (rust_ty f.fn_result))
              model.fns));
      Layout.blank;
    ]

(* The clause checks of [<f>_violation]: each breaks the call when its negation holds *)
let violation_checks ~model (f : fn_decl) =
  let variant = "ContractViolation::" ^ Names.upper_camel f.fn_name in
  let param_tys = f.fn_params @ [ (result_name, f.fn_result) ] in
  let params = result_name :: List.map fst f.fn_params in
  let check ~result_var ~clause c =
    let broken =
      Rust_expr.emit_expr_with ~prefix:"" ~model
        ~param_var:(fun v -> if v = result_name then result_var else "args." ^ v)
        ~param_tys ~params (Not c)
    in
    braces (Printf.sprintf "if %s {" broken)
      (Layout.linef "return Some(%s { clause: ContractClause::%s(%s), args, result });" variant
         clause
         (string_lit (string_of_expr c)))
  in
  let requires = List.map (check ~result_var:"result" ~clause:"Requires") f.fn_requires in
  let ensures =
    match f.fn_ensures with
    | [] -> if f.fn_requires = [] then [ Layout.line "let _ = (args, result);" ] else []
    | clauses ->
        braces ~footer:"};" "let Some(value) = result else {" (Layout.line "return None;")
        :: List.map (check ~result_var:"value" ~clause:"Ensures") clauses
  in
  Layout.concat (requires @ ensures)

let violation_function ~model (f : fn_decl) =
  Layout.concat
    [
      docs
        [
          Printf.sprintf "The first clause of `%s`'s contract a call breaks: a `requires`" f.fn_name;
          "clause its arguments break or, given its result, an `ensures` clause.";
        ];
      braces
        (Printf.sprintf
           "pub fn %s_violation(args: %s, result: Option<%s>) -> Option<ContractViolation> {"
           f.fn_name (args_struct f) (rust_ty f.fn_result))
        (Layout.concat [ violation_checks ~model f; Layout.line "None" ]);
      Layout.blank;
    ]

let samples_function ~model (f : fn_decl) =
  let sample values =
    Layout.linef "%s { %s }," (args_struct f)
      (String.concat ", "
         (List.map2
            (fun (x, _) v -> Printf.sprintf "%s: %s" x (Rust_expr.emit_expr ~model ~params:[] v))
            f.fn_params values))
  in
  Layout.concat
    [
      docs
        [
          Printf.sprintf "Arguments to check an implementation of `%s` on: Z3-synthesized" f.fn_name;
          "boundary vectors that satisfy `requires`, plus small values, the";
          "neighbours of the contract's literals, every Bool and enum value.";
        ];
      braces
        (Printf.sprintf "pub fn %s_samples() -> Vec<%s> {" f.fn_name (args_struct f))
        (braces ~footer:"]" "vec![" (Layout.concat (List.map sample (Fn_samples.for_fn model f))));
      Layout.blank;
    ]

let contract_check ~(model : model) (f : fn_decl) =
  let call =
    Printf.sprintf "fns.%s(%s)" f.fn_name
      (String.concat ", " (List.map (fun (x, _) -> "args." ^ x) f.fn_params))
  in
  textf
    {|/// Checks an implementation of `%s` against its contract: on every
/// sample whose arguments meet the `requires`, the result meets the
/// `ensures`, and a second call gives the same result. The violations
/// found, none when it passes.
pub fn check_%s_contract(fns: &dyn %s, samples: &[%s]) -> Vec<ContractViolation> {
    let mut violations = Vec::new();
    for &args in samples {
        if %s_violation(args, None).is_some() {
            continue;
        }
        let result = %s;
        if let Some(violation) = %s_violation(args, Some(result)) {
            violations.push(violation);
        } else if %s != result {
            violations.push(ContractViolation::%s { clause: ContractClause::Pure, args, result: Some(result) });
        }
    }
    violations
}

|}
    f.fn_name f.fn_name (functions_trait model) (args_struct f) f.fn_name call f.fn_name call
    (Names.upper_camel f.fn_name)

(* A method of [Checked]: checks the contract before and after the call to the shell *)
let checked_method (f : fn_decl) =
  braces
    (Printf.sprintf "fn %s(&self, %s) -> %s {" f.fn_name (typed_params f) (rust_ty f.fn_result))
    (textf
       {|let args = %s { %s };
if let Some(violation) = %s_violation(args, None) {
    self.broken(violation);
    return %s;
}
let result = self.fns.%s(%s);
if let Some(violation) = %s_violation(args, Some(result)) {
    self.broken(violation);
}
result|}
       (args_struct f) (param_names f) f.fn_name (stand_in f.fn_result) f.fn_name (param_names f)
       f.fn_name)

let checked_wrapper (model : model) =
  let trait = functions_trait model in
  let head =
    textf
      {|#[allow(dead_code)]
struct Checked<'a> {
    fns: &'a dyn %s,
    violation: std::cell::RefCell<Option<ContractViolation>>,
}

#[allow(dead_code)]
impl<'a> Checked<'a> {
    fn new(fns: &'a dyn %s) -> Self {
        Checked { fns, violation: std::cell::RefCell::new(None) }
    }

    fn broken(&self, violation: ContractViolation) {
        let mut first = self.violation.borrow_mut();
        if first.is_none() {
            *first = Some(violation);
        }
    }

    /// The first call that broke a contract.
    fn violation(self) -> Option<ContractViolation> {
        self.violation.into_inner()
    }
|}
      trait trait
  in
  Layout.concat
    [
      docs
        [
          "The shell's functions with every call's contract checked: the first";
          "call that breaks it is kept, and returns a stand-in value so that the";
          "expression making it can finish; the caller discards what it computed.";
        ];
      head;
      Layout.indent
        (Layout.concat (List.concat_map (fun f -> [ Layout.blank; checked_method f ]) model.fns));
      Layout.line "}";
      Layout.blank;
    ]

let layout (model : model) =
  Layout.concat
    ([ trait_declaration model ]
    @ List.map args_declaration model.fns
    @ [ violation_declaration model ]
    @ List.concat_map
        (fun f ->
          [ violation_function ~model f; samples_function ~model f; contract_check ~model f ])
        model.fns
    @ [ checked_wrapper model ])
