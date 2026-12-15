open Ears.Ast
open Model.Ir
open Ocaml_syntax
open Ocaml_expr
open Layout

(* A spec's pure functions are calculations the shell implements: the core takes them as a
   first-class module of type [FUNCTIONS], the last argument of [create], [restore] and [step]. Every
   call goes through a checked wrapper: arguments that break the function's requires, or a result
   that breaks its ensures, abandon the evaluation with the [contract_violation], naming the
   function, the clause and the arguments. [step] returns it as a [Contract_violated] outcome with
   the state unchanged, [create] and [restore] as a [Contract] error. *)

let args_module (f : fn_decl) = String.capitalize_ascii f.fn_name ^ "_args"
let violation_constructor (f : fn_decl) = String.capitalize_ascii f.fn_name ^ "_violation"

(* Named [_fns] where the body does not call them (warning 27 otherwise). *)
let param ~(model : model) ~calls =
  if has_fns model then Printf.sprintf " (%s : functions)" (if calls then "fns" else "_fns") else ""

let arg (model : model) = if has_fns model then " fns" else ""
let context_param ~model ~reads ~calls = Ocaml_config.param ~model ~reads ^ param ~model ~calls
let context_arg model = Ocaml_config.arg model ^ arg model

(* The body of a function that evaluates the expression [body], or [broken violation] when a call
   it makes breaks a contract *)
let contracted ~calls ~broken body =
  if not calls then indent ~by:2 body
  else
    indent ~by:2
      (concat
         [
           line "try";
           indent ~by:2 (wrap ~prefix:"(" ~suffix:")" body);
           linef "with Contract_breach violation -> %s" broken;
         ])

(* --- Types, in the implementation and the interface --- *)

let signature (f : fn_decl) =
  concat
    ([
       linef "val %s : %s -> %s" f.fn_name
         (String.concat " -> "
            (List.map (fun (x, ty) -> Printf.sprintf "%s:%s" x (ocaml_ty ty)) f.fn_params))
         (ocaml_ty f.fn_result);
     ]
    @ List.map (fun c -> linef "(* requires [%s] *)" (string_of_expr c)) f.fn_requires
    @ List.map (fun c -> linef "(* ensures [%s] *)" (string_of_expr c)) f.fn_ensures)

let args_record (f : fn_decl) =
  linef "type t = { %s }"
    (String.concat "; "
       (List.map (fun (x, ty) -> Printf.sprintf "%s : %s" x (ocaml_ty ty)) f.fn_params))

let functions_type ~(model : model) =
  concat
    [
      line "module type FUNCTIONS = sig";
      indent ~by:2 (concat (List.map signature model.fns));
      line "end";
      blank;
      line "type functions = (module FUNCTIONS)";
      blank;
    ]

let violation_type ~(model : model) =
  concat
    [
      line "type contract_violation =";
      concat
        (List.map
           (fun (f : fn_decl) ->
             linef "  | %s of { clause : contract_clause; args : %s.t; result : %s option }"
               (violation_constructor f) (args_module f) (ocaml_ty f.fn_result))
           model.fns);
      blank;
    ]

let types ~(model : model) =
  concat
    [
      line "(* The pure functions the spec calls: calculations the shell implements";
      line "   and the core takes as given. Each must be deterministic and meet its";
      line "   contract; the core checks the contract at every call. *)";
      functions_type ~model;
      concat
        (List.map
           (fun (f : fn_decl) ->
             concat
               [
                 linef "(* The arguments of a call of [%s] *)" f.fn_name;
                 linef "module %s = struct" (args_module f);
                 indent ~by:2 (args_record f);
                 line "end";
                 blank;
               ])
           model.fns);
      line "(* The clause of a contract a call breaks: a requires clause its";
      line "   arguments break, an ensures clause its result breaks, or (found only";
      line "   by the contract checks) purity: two results for the same arguments *)";
      line "type contract_clause = Requires of string | Ensures of string | Pure";
      blank;
      line "(* A call that breaks a pure function's contract *)";
      violation_type ~model;
    ]

let interface ~(model : model) =
  concat
    [
      functions_type ~model;
      concat
        (List.map
           (fun (f : fn_decl) ->
             concat
               [
                 linef "module %s : sig" (args_module f);
                 indent ~by:2 (args_record f);
                 line "end";
                 blank;
               ])
           model.fns);
      line "type contract_clause = Requires of string | Ensures of string | Pure";
      blank;
      violation_type ~model;
      concat
        (List.map
           (fun (f : fn_decl) ->
             let args = args_module f ^ ".t" and result = ocaml_ty f.fn_result in
             concat
               [
                 linef "val %s_violation : ?result:%s -> %s -> contract_violation option" f.fn_name
                   result args;
                 linef "val %s_samples : %s list" f.fn_name args;
                 linef "val check_%s_contract : functions -> %s list -> contract_violation list"
                   f.fn_name args;
                 blank;
               ])
           model.fns);
    ]

(* --- Implementation --- *)

(* The pure functions the core calls: in a rule, an invariant or the initial declaration. Only those
   get a checked wrapper, which would be an unused value otherwise. *)
let called_fns (model : model) =
  let exprs =
    List.map (fun i -> i.inv_predicate) model.invariants
    @ Option.to_list model.initial.init_where
    @ List.concat_map
        (fun r ->
          Option.to_list r.guard
          @
          match r.outcome with
          | Transition { updates; commands; _ } ->
              List.map snd updates @ List.concat_map (fun c -> c.cmd_args) commands
          | Reject _ | Ignore _ -> [])
        model.event_rules
  in
  List.filter (fun (f : fn_decl) -> calls_fns { model with fns = [ f ] } exprs) model.fns

let labelled prefix (f : fn_decl) =
  String.concat " " (List.map (fun (x, _) -> Printf.sprintf "~%s:%s%s" x prefix x) f.fn_params)

let violation_check ~model (f : fn_decl) =
  let m = args_module f in
  let clause e =
    emit_expr_with ~prefix:"" ~model
      ~param_var:(fun v -> if v = result_name then "result" else Printf.sprintf "args.%s.%s" m v)
      ~param_tys:(f.fn_params @ [ (result_name, f.fn_result) ])
      ~params:(result_name :: List.map fst f.fn_params)
      e
  in
  let check kind e =
    [ linef "if not (%s) then broken (%s %S)" (clause e) kind (string_of_expr e); line "else" ]
  in
  let body =
    match (f.fn_requires, f.fn_ensures) with
    | [], [] -> [ line "ignore (args, result);"; line "None" ]
    | requires, ensures ->
        [
          linef "let broken clause = Some (%s { clause; args; result }) in"
            (violation_constructor f);
          concat (List.concat_map (check "Requires") requires);
        ]
        @
        if ensures = [] then [ line "None" ]
        else
          [
            line "match result with";
            line "| None -> None";
            line "| Some result ->";
            indent ~by:4 (concat (List.concat_map (check "Ensures") ensures @ [ line "None" ]));
          ]
  in
  concat
    [
      linef "(* The first clause of %s's contract a call breaks: a requires clause" f.fn_name;
      line "   its arguments break or, given its result, an ensures clause *)";
      linef "let %s_violation ?result (args : %s.t) : contract_violation option =" f.fn_name m;
      indent ~by:2 (concat body);
      blank;
    ]

let checked_wrapper (f : fn_decl) =
  let raise_on violation_call =
    linef "Option.iter (fun violation -> raise (Contract_breach violation)) (%s);" violation_call
  in
  concat
    [
      linef "(* %s through the shell's implementation, its contract checked *)" f.fn_name;
      linef "let checked_%s (fns : functions) %s : %s =" f.fn_name
        (String.concat " "
           (List.map (fun (x, ty) -> Printf.sprintf "~(%s : %s)" x (ocaml_ty ty)) f.fn_params))
        (ocaml_ty f.fn_result);
      indent ~by:2
        (concat
           [
             line "let module F = (val fns) in";
             linef "let args = { %s.%s } in" (args_module f)
               (String.concat "; " (List.map fst f.fn_params));
             raise_on (f.fn_name ^ "_violation args");
             linef "let result = F.%s %s in" f.fn_name (labelled "" f);
             raise_on (f.fn_name ^ "_violation ~result args");
             line "result";
           ]);
      blank;
    ]

let samples ~model (f : fn_decl) =
  let m = args_module f in
  concat
    [
      linef "(* Arguments to check an implementation of %s on: Z3-synthesized" f.fn_name;
      line "   boundary vectors that satisfy requires, plus small values, the";
      line "   neighbours of the contract's literals, every Bool and enum value *)";
      linef "let %s_samples : %s.t list =" f.fn_name m;
      line "  [";
      concat
        (List.map
           (fun sample ->
             linef "    { %s };"
               (String.concat "; "
                  (List.map2
                     (fun (x, _) v ->
                       Printf.sprintf "%s.%s = %s" m x (emit_expr ~model ~params:[] v))
                     f.fn_params sample)))
           (Fn_samples.for_fn model f));
      line "  ]";
      blank;
    ]

let contract_check (f : fn_decl) =
  let m = args_module f in
  let call = Printf.sprintf "F.%s %s" f.fn_name (labelled ("args." ^ m ^ ".") f) in
  concat
    [
      linef "(* Checks an implementation of %s against its contract: on every" f.fn_name;
      line "   sample whose arguments meet the requires, the result meets the";
      line "   ensures, and a second call gives the same result. The violations";
      line "   found, none when it passes. *)";
      linef
        "let check_%s_contract (fns : functions) (samples : %s.t list) : contract_violation list ="
        f.fn_name m;
      indent ~by:2
        (concat
           [
             line "let module F = (val fns) in";
             line "List.filter_map";
             indent ~by:2
               (concat
                  [
                    linef "(fun (args : %s.t) ->" m;
                    indent ~by:2
                      (concat
                         [
                           linef "if Option.is_some (%s_violation args) then None" f.fn_name;
                           line "else";
                           indent ~by:2
                             (concat
                                [
                                  linef "let result = %s in" call;
                                  linef "match %s_violation ~result args with" f.fn_name;
                                  line "| Some violation -> Some violation";
                                  line "| None ->";
                                  indent ~by:4
                                    (concat
                                       [
                                         linef "if %s <> result then" call;
                                         linef
                                           "  Some (%s { clause = Pure; args; result = Some result \
                                            })"
                                           (violation_constructor f);
                                         line "else None)";
                                       ]);
                                ]);
                         ]);
                    line "samples";
                  ]);
           ]);
      blank;
    ]

let implementation ~(model : model) =
  let called = called_fns model in
  concat
    [
      when_ (called <> []) (fun () ->
          concat
            [
              line "(* Abandons the evaluation of a call that breaks a contract *)";
              line "exception Contract_breach of contract_violation";
              blank;
            ]);
      concat
        (List.map
           (fun (f : fn_decl) ->
             concat
               [
                 violation_check ~model f;
                 when_ (List.memq f called) (fun () -> checked_wrapper f);
                 samples ~model f;
                 contract_check f;
               ])
           model.fns);
    ]
