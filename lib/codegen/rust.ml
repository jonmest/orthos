open Model.Ir

let generate ?(migrations = []) (model : model) : string =
  let helpers = Rust_helpers.collect_helpers ~model ~migrations in
  Layout.render
    (Layout.concat
       [
         Layout.text (Header.line ~style:Slash ~target:"rust" model);
         Layout.linef "// Domain: %s" model.domain;
         Layout.blank;
         Rust_helpers.runtime_helpers helpers;
         Rust_types.layout model;
         Rust_events.layout model;
         Rust_commands.layout model;
         Rust_outcome.layout model;
         Layout.when_ (has_configs model) (fun () -> Rust_config.layout model);
         Layout.when_ (has_fns model) (fun () -> Rust_fns.layout model);
         Rust_invariants.errors_layout ~has_migrations:(migrations <> []) model;
         Rust_invariants.create_layout model model.initial;
         Rust_codec.layout ~model ~migrations model.identity;
         Rust_step.layout ~model;
       ])
