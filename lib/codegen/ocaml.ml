open Model.Ir
open Layout

(* Spec Int is unbounded and native int is 63-bit: arithmetic raises on overflow rather than
   wrapping. Sets and partial maps are unordered. *)
let prelude =
  concat [ text Runtime.ocaml_int_checked; blank; text Runtime.ocaml_collection_eq; blank ]

let header (model : model) =
  concat
    [
      text (Header.line ~style:Ocaml ~target:"ocaml" model);
      linef "(* Domain: %s *)" model.domain;
      blank;
    ]

let types ~(model : model) =
  concat
    [
      Ocaml_types.status_type model.states;
      Ocaml_types.sub_and_enum_modules ~model;
      Ocaml_types.named_types ~model;
      Ocaml_types.state_section ~model;
    ]

let configuration ~(model : model) ~migrations =
  concat
    [
      when_ (has_configs model) (fun () -> Ocaml_config.configure ~model);
      when_ (has_fns model) (fun () -> Ocaml_fns.implementation ~model);
      Ocaml_invariants.errors ~has_migrations:(migrations <> []) ~model;
      Ocaml_invariants.create ~model model.initial;
      Ocaml_codec.codec ~model ~migrations model.identity;
    ]

let generate ?(migrations = []) (model : model) : string =
  let migrations = Migration_chain.frozen migrations in
  render
    (concat
       [
         header model;
         prelude;
         types ~model;
         Ocaml_events.events ~model;
         Ocaml_commands.commands ~model;
         when_ (has_fns model) (fun () -> Ocaml_fns.types ~model);
         Ocaml_outcome.outcome ~model;
         configuration ~model ~migrations;
         Ocaml_step.step ~model;
       ])

let generate_mli ?migrations model = render (Ocaml_interface.generate ?migrations model)
