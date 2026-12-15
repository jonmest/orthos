(** The spec AST: the core declarations and expressions ({!Ast_core}), state-scoped payloads
    ({!Ast_payload}) and temporal rules ({!Ast_temporal}), under one name. *)

include module type of struct
  include Ast_core
end

include module type of struct
  include Ast_payload
end

include module type of struct
  include Ast_temporal
end
