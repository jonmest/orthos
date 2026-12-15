(** The TypeScript test generator ([orthos gen --target ts-test]): property tests of the generated
    core against the spec's invariants and command boundaries, and a conformance suite for an
    imperative shell. *)

val generate :
  ?core_module:string -> ?use_number:bool -> ?use_camel:bool -> Model.Ir.model -> string
(** The tests of the model, importing the core from [core_module] (default ["./core"]). *)
