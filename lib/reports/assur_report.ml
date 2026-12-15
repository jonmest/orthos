open Ears.Ast
open Ears.Finding

type rule_kind_label = Invariant | Forbid_emit | Temporal | Transition | Reject | Ignore

type rule_assurance = {
  rule_id : string;
  kind : rule_kind_label;
  critical : bool;
  level : string;
  assumes_fns : string list;
  finding_kinds : string list;
}

type extra_assurance = { subject : string; level : string }

type fn_assurance = {
  fn_name : string;
  requires : string list;
  ensures : string list;
  realizable : bool;
  z3_boundary_vectors : int;
  level : string;
}

type target_validation = {
  target : string;
  status : [ `Proved of int * int | `Failed of string | `Skipped ];
}

type t = {
  domain : string;
  spec_hash : string;
  depth : int;
  rules : rule_assurance list;
  obligations : extra_assurance list;
  correlations : extra_assurance list;
  fns : fn_assurance list;
  codegen : target_validation list;
  errors : int;
  warnings : int;
  findings : finding list;
}

let string_of_kind_label = function
  | Invariant -> "invariant"
  | Forbid_emit -> "forbid-emit"
  | Temporal -> "temporal"
  | Transition -> "transition"
  | Reject -> "reject"
  | Ignore -> "ignore"

let kind_label_of_rule (r : rule) =
  match r.kind with
  | Ubiquitous _ | StateDriven _ -> Invariant
  | StateForbidEmit _ -> Forbid_emit
  | Temporal _ -> Temporal
  | EventDriven { outcome = Transition _; _ } -> Transition
  | EventDriven { outcome = Reject _; _ } -> Reject
  | EventDriven { outcome = Ignore _; _ } -> Ignore

let level_string = function
  | Proved Inductive -> "proved (inductive)"
  | Proved Strengthened -> "proved (inferred lemmas)"
  | Proved Spacer -> "proved (spacer)"
  | Bounded 0 -> "checked (1-step)"
  | Bounded k -> Printf.sprintf "model-checked (depth %d)" k
  | Violated -> "violated"

let find_rule_evidence evidence id =
  Option.bind evidence (fun evs ->
      List.find_map
        (fun (e : evidence) ->
          match e.subject with
          | Rule rid when rid = id -> Some e.level
          | Rule _ | Obligation _ | Correlation _ -> None)
        evs)

let validate_target ~imported_specs spec model target =
  let run gen validate =
    match gen model with
    | exception Invalid_argument msg -> `Failed ("codegen error: " ^ msg)
    | code -> (
        match validate spec code with
        | Ok { Validate.Equiv.events_checked; branches_checked } ->
            `Proved (events_checked, branches_checked)
        | Error f -> `Failed (Validate.Equiv.string_of_failure f))
  in
  let status =
    match target with
    | "ts" -> run (fun m -> Codegen.Ts.generate m) (Validate.Equiv.validate_ts ~imported_specs)
    | "rust" ->
        run (fun m -> Codegen.Rust.generate m) (Validate.Equiv.validate_rust ~imported_specs)
    | "ocaml" ->
        run (fun m -> Codegen.Ocaml.generate m) (Validate.Equiv.validate_ocaml ~imported_specs)
    | _ -> `Skipped
  in
  { target; status }

(* What a rule's evidence level reads when the checker gave none for it *)
let unproved_level ~depth ~evidence ~has_error =
  match (evidence, has_error) with
  | None, _ -> "unverified (spec has static errors)"
  | Some _, true -> "violated"
  | Some _, false ->
      if depth > 0 then Printf.sprintf "checked (consistent, depth %d)" depth
      else "checked (1-step consistent)"

let rule_assurance ~depth ~findings ~evidence (spec : spec) (r : rule) =
  let rule_findings = List.filter (fun (f : finding) -> List.mem r.id f.rule_ids) findings in
  let finding_kinds =
    List.sort_uniq String.compare
      (List.map (fun (f : finding) -> string_of_kind f.kind) rule_findings)
  in
  let has_error = List.exists (fun f -> f.severity = Error) rule_findings in
  let level =
    match find_rule_evidence evidence r.id with
    | Some level -> level_string level
    | None -> unproved_level ~depth ~evidence ~has_error
  in
  {
    rule_id = r.id;
    kind = kind_label_of_rule r;
    critical = r.critical;
    level;
    assumes_fns = contracts_assumed spec r;
    finding_kinds;
  }

(* The evidence the checker gave for the subjects [subject_of] picks out *)
let extra_assurances ~evidence subject_of =
  match evidence with
  | None -> []
  | Some evs ->
      List.filter_map
        (fun (e : evidence) ->
          Option.map
            (fun subject -> { subject; level = level_string e.level })
            (subject_of e.subject))
        evs

let obligations ~evidence =
  extra_assurances ~evidence (function
    | Obligation resource -> Some resource
    | Rule _ | Correlation _ -> None)

let correlations ~evidence =
  extra_assurances ~evidence (function
    | Correlation command -> Some command
    | Rule _ | Obligation _ -> None)

let fn_assurance ~findings (spec : spec) (f : fn_decl) =
  let realizable =
    not
      (List.exists
         (fun (fd : finding) ->
           fd.kind = UnrealizableContract
           && String.starts_with
                ~prefix:("no result meets the ensures of " ^ f.fn_name ^ " ")
                fd.message)
         findings)
  in
  let z3_boundary_vectors = List.length (Smt.Fn_vectors.synthesize ~enums:spec.enums f) in
  let level =
    if not realizable then "unrealizable contract"
    else
      Printf.sprintf "contract-checked at runtime + %d Z3 boundary vectors + property-tested"
        z3_boundary_vectors
  in
  {
    fn_name = f.fn_name;
    requires = List.map string_of_expr f.fn_requires;
    ensures = List.map string_of_expr f.fn_ensures;
    realizable;
    z3_boundary_vectors;
    level;
  }

(* The generated cores are validated only for a spec the checker gave evidence for *)
let codegen_validation ~imported_specs ~validate_targets ~evidence spec =
  match evidence with
  | None -> List.map (fun target -> { target; status = `Skipped }) validate_targets
  | Some _ ->
      let model = Model.Ir.of_spec ~imported_specs spec in
      List.map (validate_target ~imported_specs spec model) validate_targets

let build ?(imported_specs = []) ?(validate_targets = [ "ts"; "rust"; "ocaml" ]) ~depth ~findings
    ~evidence (spec : spec) =
  let imported_states = List.map (fun (alias, (s : spec)) -> (alias, s.states)) imported_specs in
  let rules = List.map (rule_assurance ~depth ~findings ~evidence spec) spec.rules in
  let obligations = obligations ~evidence and correlations = correlations ~evidence in
  let fns = List.map (fn_assurance ~findings spec) spec.fns in
  let count severity = List.length (List.filter (fun f -> f.severity = severity) findings) in
  let codegen = codegen_validation ~imported_specs ~validate_targets ~evidence spec in
  {
    domain = spec.domain;
    spec_hash = Ears.Spec_hash.hash ~imported_states spec;
    depth;
    rules;
    obligations;
    correlations;
    fns;
    codegen;
    errors = count Error;
    warnings = count Warning;
    findings;
  }

let to_markdown (r : t) =
  let buf = Buffer.create 1024 in
  let add fmt = Printf.bprintf buf fmt in
  add "# Assurance Report — %s\n\n" r.domain;
  add "- **Spec hash:** `%s`\n" r.spec_hash;
  add "- **BMC search depth:** %d\n" r.depth;
  add "- **Findings:** %d errors, %d warnings\n\n" r.errors r.warnings;
  add "## Rules\n\n";
  add "| Rule | Kind | Evidence | Assumes | Findings |\n";
  add "| --- | --- | --- | --- | --- |\n";
  List.iter
    (fun (ra : rule_assurance) ->
      let assumes = if ra.assumes_fns = [] then "—" else String.concat ", " ra.assumes_fns in
      let fks = if ra.finding_kinds = [] then "—" else String.concat ", " ra.finding_kinds in
      add "| `%s`%s | %s | %s | %s | %s |\n" ra.rule_id
        (if ra.critical then " (@critical)" else "")
        (string_of_kind_label ra.kind) ra.level assumes fks)
    r.rules;
  add "\n";
  if r.obligations <> [] then (
    add "## Resource Obligations\n\n";
    add "| Resource | Evidence |\n| --- | --- |\n";
    List.iter (fun (o : extra_assurance) -> add "| `%s` | %s |\n" o.subject o.level) r.obligations;
    add "\n");
  if r.correlations <> [] then (
    add "## Reply Correlations\n\n";
    add "| Command | Evidence |\n| --- | --- |\n";
    List.iter (fun (c : extra_assurance) -> add "| `%s` | %s |\n" c.subject c.level) r.correlations;
    add "\n");
  if r.fns <> [] then (
    add "## Pure Functions (Host Trust Boundary)\n\n";
    add "| Function | Realizable | Z3 Vectors | Assurance |\n";
    add "| --- | --- | --- | --- |\n";
    List.iter
      (fun (f : fn_assurance) ->
        add "| `%s` | %s | %d | %s |\n" f.fn_name
          (if f.realizable then "yes" else "no")
          f.z3_boundary_vectors f.level)
      r.fns;
    add "\n");
  if r.codegen <> [] then (
    add "## Generated Core Equivalence (Translation Validation)\n\n";
    add "| Target | Status |\n| --- | --- |\n";
    List.iter
      (fun (tv : target_validation) ->
        let st =
          match tv.status with
          | `Proved (ev, br) -> Printf.sprintf "proved equivalent (%d events, %d branches)" ev br
          | `Failed msg -> "FAILED: " ^ msg
          | `Skipped -> "skipped"
        in
        add "| `%s` | %s |\n" tv.target st)
      r.codegen;
    add "\n");
  add "## Unverified Boundary\n\n";
  add
    "- Imperative I/O shell (database, HTTP, queues): verify via `orthos verify --trace` and shell \
     conformance tests.\n";
  if r.fns <> [] then
    add
      "- Host `pure fn` bodies: checked at runtime and by Z3 boundary + property tests, not \
       statically proved.\n";
  Buffer.contents buf

let to_json ~file (r : t) : Yojson.Safe.t =
  `Assoc
    [
      ("schema_version", `Int 1);
      ("file", `String file);
      ("domain", `String r.domain);
      ("spec_hash", `String r.spec_hash);
      ("depth", `Int r.depth);
      ("errors", `Int r.errors);
      ("warnings", `Int r.warnings);
      ( "rules",
        `List
          (List.map
             (fun (ra : rule_assurance) ->
               `Assoc
                 [
                   ("rule_id", `String ra.rule_id);
                   ("kind", `String (string_of_kind_label ra.kind));
                   ("critical", `Bool ra.critical);
                   ("level", `String ra.level);
                   ("assumes_fns", Json_util.string_list ra.assumes_fns);
                   ("finding_kinds", Json_util.string_list ra.finding_kinds);
                 ])
             r.rules) );
      ( "obligations",
        `List
          (List.map
             (fun (o : extra_assurance) ->
               `Assoc [ ("resource", `String o.subject); ("level", `String o.level) ])
             r.obligations) );
      ( "correlations",
        `List
          (List.map
             (fun (c : extra_assurance) ->
               `Assoc [ ("command", `String c.subject); ("level", `String c.level) ])
             r.correlations) );
      ( "pure_fns",
        `List
          (List.map
             (fun (f : fn_assurance) ->
               `Assoc
                 [
                   ("name", `String f.fn_name);
                   ("requires", Json_util.string_list f.requires);
                   ("ensures", Json_util.string_list f.ensures);
                   ("realizable", `Bool f.realizable);
                   ("z3_boundary_vectors", `Int f.z3_boundary_vectors);
                   ("level", `String f.level);
                 ])
             r.fns) );
      ( "codegen",
        `List
          (List.map
             (fun (tv : target_validation) ->
               let fields =
                 match tv.status with
                 | `Proved (ev, br) ->
                     [
                       ("status", `String "proved");
                       ("events_checked", `Int ev);
                       ("branches_checked", `Int br);
                     ]
                 | `Failed msg -> [ ("status", `String "failed"); ("error", `String msg) ]
                 | `Skipped -> [ ("status", `String "skipped") ]
               in
               `Assoc (("target", `String tv.target) :: fields))
             r.codegen) );
    ]
