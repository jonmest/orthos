(* Name resolution and type checking of a parsed spec. Runs before Z3 and
   codegen, which assume every name resolves and every expression is
   well-typed. *)

open Ast
open Finding
open Vty
open Typecheck_env
open Infer
open Typecheck_decls
open Typecheck_rules
open Typecheck_values
open Typecheck_lifecycle
open Info_flow
open Unused_decls

let suggest = Suggest.suggest

(* [imported_specs] maps import aliases to parsed specs; an alias without
   an entry still resolves, but its states are not checked. *)
let check ?(imported_specs : (string * spec) list = []) (spec : spec) : finding list =
  let findings = ref [] in
  let report ~ids ~line kind message =
    findings := Finding.make ?line Error kind ids message :: !findings
  in
  let ctx =
    {
      spec;
      imported = imported_specs;
      aliases = List.map (fun i -> i.import_alias) spec.imports;
      report;
    }
  in
  check_declarations ctx;
  check_rule_ids ctx;
  check_field_roles ctx;
  check_initial ctx;
  check_terminal ctx;
  check_constants ctx;
  check_predicates ctx;
  check_fns ctx;
  List.iter (check_rule ctx) spec.rules;
  check_information_flow ctx spec;
  List.rev !findings @ unused_declarations spec

(* A definitions file is checked as a spec with nothing but its constants
   and predicates: no field, state or event, so a predicate body that
   reads anything but its params, the constants and the predicates
   defined before it is an error *)
let check_definitions (d : definitions) : finding list =
  let spec =
    {
      imports = [];
      uses = [];
      domain = "";
      version = 1;
      enums = [];
      types = [];
      records = [];
      consts = d.def_consts;
      configs = [];
      entity_name = "";
      states = [];
      payloads = [];
      initial = { init_state = ""; init_where = None; init_line = 0 };
      terminal = None;
      fields = [];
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
      predicates = d.def_predicates;
      fns = [];
      rules = [];
    }
  in
  let findings = ref [] in
  let report ~ids ~line kind message =
    findings := Finding.make ?line Error kind ids message :: !findings
  in
  let ctx = { spec; imported = []; aliases = []; report } in
  check_constants ctx;
  check_predicates ctx;
  List.rev !findings

(* An expression outside the spec's rules, such as a migration's, over
   the spec's fields and [params]: its type must be [expected] *)
let check_expr ?(imported_specs : (string * spec) list = []) ?(params = []) ?state
    ?(convert = false) (spec : spec) ~ids ~line ~what ~(expected : ty) (e : expr) : finding list =
  let findings = ref [] in
  let report ~ids ~line kind message =
    findings := Finding.make ?line Error kind ids message :: !findings
  in
  let ctx =
    {
      spec;
      imported = imported_specs;
      aliases = List.map (fun i -> i.import_alias) spec.imports;
      report;
    }
  in
  let scope =
    {
      top with
      ids;
      line = Some line;
      params = List.map (fun (p, t) -> (p, vty_of_ty t)) params;
      callable = spec.predicates;
      pinned = state;
      admitted = Option.to_list state;
      context = "it is not evaluated in one of them";
    }
  in
  let t = infer ctx scope e in
  let fits =
    if convert then compatible (erase_vty (vty_of_ty expected)) (erase_vty t)
    else compatible (vty_of_ty expected) t
  in
  if not fits then
    error ctx scope TypeMismatch "%s is %s, but `%s` is %s" what (string_of_ty expected)
      (string_of_expr e) (string_of_vty t);
  List.rev !findings
