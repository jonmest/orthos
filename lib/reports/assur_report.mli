(** Assurance report ([orthos doc --as assurance], ASSUR-01): shows per rule, per resource
    obligation / correlation, per [pure fn], and per generated core target where mathematical proof
    ends and testing/runtime checks begin. *)

type rule_kind_label = Invariant | Forbid_emit | Temporal | Transition | Reject | Ignore

type rule_assurance = {
  rule_id : string;
  kind : rule_kind_label;
  critical : bool;  (** marked [@critical]: lint requires a proof *)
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
  findings : Ears.Finding.finding list;
}

val build :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?validate_targets:string list ->
  depth:int ->
  findings:Ears.Finding.finding list ->
  evidence:Ears.Finding.evidence list option ->
  Ears.Ast.spec ->
  t

val to_markdown : t -> string
val to_json : file:string -> t -> Yojson.Safe.t
