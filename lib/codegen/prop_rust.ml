open Model.Ir

let generate ?(core_crate = "core_mod") (model : model) : string =
  Layout.render
    (Layout.concat
       [
         Layout.text (Header.line ~style:Slash ~target:"rust-test" model);
         Layout.linef "// Property-based core tests for %s (CORE-05, zero external crates)"
           model.domain;
         Layout.blank;
         Layout.linef "use %s::*;" core_crate;
         Layout.blank;
         Layout.text Runtime.rust_rng;
         Layout.blank;
         Prop_rust_events.random_event model;
         Prop_rust_run.command_boundary model;
         Prop_rust_run.property_runner ~core_crate model;
       ])
