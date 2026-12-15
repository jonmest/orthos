(** The TypeScript simulation generator ([orthos gen --target ts-sim]): a seeded random run of the
    generated core, written as an ITF trace that [orthos verify] replays. *)

val generate :
  ?core_module:string -> ?use_number:bool -> ?use_camel:bool -> Model.Ir.model -> string
(** The harness for the model, importing the core from [core_module] (default ["./core"]). *)
