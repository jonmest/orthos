(** The machine-readable report printed by [--format json] (schema version {!version}, documented in
    the README). Changes to the shape bump the version; adding fields does not. *)

val version : int

type located = { file : string; finding : Finding.finding }
(** A finding together with the file its [line] refers to. *)

val to_json :
  command:string ->
  file:string ->
  ?trace:string ->
  ?evidence:Finding.evidence list ->
  ?assumes:(string * string list) list ->
  ok:bool ->
  located list ->
  Yojson.Safe.t
(** The whole report of one command run over [file] (the spec, or the IR for [gen]). [trace] is the
    replayed trace, for [verify]. [evidence], for [lint], is how strongly each safety rule was
    established (["evidence"]) and each obligation (["obligations"], when the spec declares any).
    [assumes] maps a rule's ID to the pure functions whose contracts its evidence assumes
    ({!Ast.contracts_assumed}), listed as ["assumes"]. [ok] mirrors a zero exit status. *)

(** The encoders {!to_json} is built from, for documents that embed their values. *)

val witness_json : Finding.witness -> Yojson.Safe.t

val step_json : before:Finding.witness -> Finding.step -> Yojson.Safe.t
(** A step of a path as its event, params, how it was handled, the commands it emitted, the fields
    it changed from [before] and (when there are any) the names of those of [before] it no longer
    has. *)

val counterexample_json : Finding.counterexample -> Yojson.Safe.t
(** A path: the initial state in full, then each step ({!step_json}). *)

val finding_json : located -> Yojson.Safe.t

val evidence_json : ?assumes:string list -> Finding.evidence -> Yojson.Safe.t
(** With ["assumes"]: the pure functions whose contracts it assumes, when there are any. *)

val level_json : Finding.level -> (string * Yojson.Safe.t) list
(** A level's members of an evidence object: ["level"], then ["method"] (proved) or ["depth"]
    (bounded). *)

val subject_json : Finding.subject -> string * Yojson.Safe.t
(** ["rule": id] or ["obligation": resource]. *)
