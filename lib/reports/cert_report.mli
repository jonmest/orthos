(** Write an auditable proof certificate bundle ([certificate.json] + [.smt2] files) and optionally
    verify every obligation with an external solver. *)

type check_status = Not_checked | Verified | Failed of string

type written_obligation = {
  name : string;
  rel_path : string;
  sha256 : string;
  check : check_status;
}

type written_rule = {
  rule_id : string;
  method_name : string option;
  lemmas : string list;
  obligations : written_obligation list;
  unproved_reason : string option;
}

type report = {
  domain : string;
  spec_hash : string;
  out_dir : string;
  checker : string option;
  rules : written_rule list;
}

val write_bundle :
  out_dir:string -> ?check_with:string -> Lint.Certify.bundle -> (report, string) result
(** [write_bundle ~out_dir ?check_with bundle] creates [out_dir] (if needed), writes each obligation
    [.smt2] file, optionally checks each with [check_with], and writes [out_dir/certificate.json].
*)

val all_proved : report -> bool
(** [all_proved r] when every rule was proved, whether or not its obligations were checked by an
    external solver. *)

val all_verified : report -> bool
(** [all_verified r] when every rule was proved and every obligation was checked by an external
    solver. An unchecked obligation is not verified. *)

val to_json : report -> Yojson.Safe.t
val to_text : report -> string
