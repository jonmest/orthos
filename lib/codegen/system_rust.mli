(** SYS-01 Rust code generator for [.system] router/composition files. Generates a pure, atomic
    Sans-I/O [step(world, event)] function that delegates to each member spec's generated Rust core
    and executes [create], [step], [step every], [reject], and [ignore] rules atomically. *)

val generate : System.Load.t -> string
