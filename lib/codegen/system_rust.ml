let generate (loaded : System.Load.t) : string =
  let ctx = System_rust_ctx.of_loaded loaded in
  (* Built before the helpers are chosen: the handlers record the ones they call *)
  let handlers = System_rust_handlers.layout ctx in
  let helpers = List.filter (fun h -> List.mem h !(ctx.helpers)) Rust_operators.Helper.all in
  Layout.render
    (Layout.concat [ System_rust_types.layout ctx; Rust_helpers.runtime_helpers helpers; handlers ])
