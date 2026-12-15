(** A member core as a system sees it: its module, the types of its fields and the values handed to
    it. *)

val rust_ty : Ears.Ast.ty -> string
(** The Rust type of a member's field in the system: states and enum values travel as strings. *)

val mod_of_import : Ears.Ast.import_decl -> string
(** The module of the core an import brings in. *)

val member_mod : sys:Ears.System_ast.t -> string -> string
(** The module of the core a member alias imports. *)

val default_rust_val : mod_name:string -> Ears.Ast.spec -> string -> Ears.Ast.ty -> string
(** The value a field takes when a rule creates a member without giving one: the literal the initial
    condition pins, else the zero of its type. *)

val read_member_field : mod_name:string -> sp:Ears.Ast.spec -> state_expr:string -> string -> string
(** The expression reading a field of a member state. *)

val owned_arg : ty:Ears.Ast.ty -> is_str_ref:bool -> string -> string
(** An argument expression as an owned value of the field's type. *)
