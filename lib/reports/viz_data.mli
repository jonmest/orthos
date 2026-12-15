(** The data a diagram page embeds. *)

val spec_to_json : Ears.Ast.spec -> Yojson.Basic.t
(** States, fields, invariants, transitions and declined events of a spec, as the script of the page
    reads them. *)
