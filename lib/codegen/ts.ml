open Model.Ir
module L = Layout

let header ~mode ~(model : model) =
  L.concat
    [
      L.text (Header.line ~style:Slash ~target:"ts" model);
      L.when_ (mode.Ts_syntax.numbers = Number) (fun () ->
          L.line
            "// Note: --ts-number enabled (Int compiles to IEEE-754 safe integer `number` instead \
             of `bigint`)");
      L.linef "// Domain: %s" model.domain;
      L.blank;
    ]

let generate_in_modes ~mode ~migrations model =
  let core = Ts_core.section ~mode ~model and codec = Ts_codec.section ~mode ~migrations ~model in
  Layout.render
    (L.concat
       [
         header ~mode ~model;
         Ts_types.section ~mode ~migrations ~model;
         core;
         Ts_helpers.called_by ~mode (L.concat [ core; codec ]);
         codec;
       ])

let generate ?(migrations = []) ?(use_number = false) ?(use_camel = false) (model : model) : string
    =
  generate_in_modes ~mode:(Ts_syntax.mode_of_flags ~use_number ~camel:use_camel) ~migrations model

let generate_modular ?(migrations = []) ?(use_number = false) ?(use_camel = false) (model : model) :
    (string * string) list =
  let mode = Ts_syntax.mode_of_flags ~use_number ~camel:use_camel in
  Ts_modules.files ~mode ~header:(header ~mode ~model) ~migrations ~model
