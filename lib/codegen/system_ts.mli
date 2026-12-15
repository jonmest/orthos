(** SYS-01 TypeScript code generator for [.system] router/composition files. Generates a pure,
    atomic Sans-I/O [step(world, event)] function that imports each member spec's generated
    TypeScript core and executes [create], [step], [step every], [reject], and [ignore] rules
    atomically. *)

val generate : ?use_number:bool -> ?use_camel:bool -> System.Load.t -> string
