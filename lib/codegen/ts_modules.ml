module L = Layout

(* The modular layout: [types.ts], [core.ts] and [codec.ts] import from one
   another, and [index.ts] re-exports them *)

let index =
  L.text {|export * from "./types.js";
export * from "./core.js";
export * from "./codec.js";|}

(* The files of the modules, each behind [header] *)
let files ~mode ~header ~migrations ~model =
  let types = Ts_imports.types_module ~from:"./types.js" model in
  let core = Ts_imports.core_module ~from:"./core.js" model in
  let file body = Layout.render (L.concat [ header; body ]) in
  [
    ("types.ts", file (Ts_types.section ~mode ~migrations ~model));
    ("core.ts", file (Ts_imports.importing ~mode [ types ] (Ts_core.section ~mode ~model)));
    ( "codec.ts",
      file (Ts_imports.importing ~mode [ types; core ] (Ts_codec.section ~mode ~migrations ~model))
    );
    ("index.ts", file index);
  ]
