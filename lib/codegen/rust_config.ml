open Ears.Ast
open Model.Ir
open Rust_syntax

let config_struct (model : model) = model.domain ^ "Config"

(* The extra parameter of a function that takes the configuration, named
   [_config] where the body does not read it (an unused parameter is a
   warning); nothing for a spec without one *)
let config_param ~(model : model) ~reads =
  if has_configs model then
    Printf.sprintf ", %s: &%s" (if reads then "config" else "_config") (config_struct model)
  else ""

let config_arg (model : model) = if has_configs model then ", config" else ""

let field_accessor (c : config_decl) =
  let f = Names.rust_ident c.config_name in
  match c.config_ty with
  | TString -> braces (Printf.sprintf "pub fn %s(&self) -> &str {" f) (Layout.linef "&self.%s" f)
  | TNamed n when erase n.named_base = TString ->
      braces (Printf.sprintf "pub fn %s(&self) -> &%s {" f n.named_name) (Layout.linef "&self.%s" f)
  | TInt | TBool | TEnum _ | TState _ | TRef _ | TNamed _ | TSet _ | TMap _ ->
      braces
        (Printf.sprintf "pub fn %s(&self) -> %s {" f (rust_ty c.config_ty))
        (Layout.linef "self.%s" f)

let configure_body ~(model : model) =
  let checked =
    List.filter_map (fun c -> Option.map (fun w -> (c, w)) c.config_where) model.configs
  in
  if checked = [] then Layout.line "Ok(config)"
  else
    Layout.concat
      [
        Layout.line "let mut errors = Vec::new();";
        Layout.concat
          (List.map
             (fun (c, where) ->
               braces
                 (Printf.sprintf "if %s {" (Rust_expr.emit_expr ~model ~params:[] (Not where)))
                 (Layout.linef "errors.push(ConfigError { name: %s });" (string_lit c.config_name)))
             checked);
        if_else "errors.is_empty()" (Layout.line "Ok(config)") (Layout.line "Err(errors)");
      ]

(* A spec's configuration values are fixed when the system is deployed. [configure] checks their
   [where] and builds the config struct, whose fields are private, so [create], [restore] and
   [step] (which borrow it as their last argument) never see unchecked values. Nothing persists
   it. *)
let layout (model : model) =
  let config = config_struct model in
  let values = config ^ "Values" in
  let field c = Names.rust_ident c.config_name in
  let fields ~prefix =
    Layout.concat
      (List.map
         (fun c -> Layout.linef "%s%s: %s," prefix (field c) (rust_ty c.config_ty))
         model.configs)
  in
  Layout.concat
    [
      docs
        [
          "The configuration values of a deployment: fixed when the system is";
          Printf.sprintf "deployed, the same for every %s, and never persisted." model.entity_name;
        ];
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces (Printf.sprintf "pub struct %s {" values) (fields ~prefix:"pub ");
      Layout.blank;
      docs [ "Configuration values that `configure` checked: only it builds one." ];
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces (Printf.sprintf "pub struct %s {" config) (fields ~prefix:"");
      Layout.blank;
      braces
        (Printf.sprintf "impl %s {" config)
        (blank_separated (List.map field_accessor model.configs));
      Layout.blank;
      Layout.text Runtime.rust_config_error;
      Layout.blank;
      docs
        [
          "The configuration for `create`, `restore` and `step`, or an error";
          "for each value that violates its `where`.";
        ];
      braces
        (Printf.sprintf "pub fn configure(values: %s) -> Result<%s, Vec<ConfigError>> {" values
           config)
        (Layout.concat
           [
             braces ~footer:"};"
               (Printf.sprintf "let config = %s {" config)
               (Layout.concat
                  (List.map
                     (fun c -> Layout.linef "%s: values.%s," (field c) (field c))
                     model.configs));
             configure_body ~model;
           ]);
      Layout.blank;
    ]
