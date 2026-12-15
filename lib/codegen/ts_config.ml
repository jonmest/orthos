open Ears.Ast
open Model.Ir
open Ts_syntax
open Ts_names
module L = Layout

(* A spec's configuration values are fixed when the system is deployed.
   The shell builds them once with [configure], which checks their
   [where]; the result has a type no other code can build, so [create],
   [restore] and [step] (which take it as their last argument) never see
   unchecked values. Nothing persists them: [restore] checks a record
   against the configuration it is given. *)

let types ~mode ~(model : model) =
  let config_type = config_type model in
  let values_type = config_type ^ "Values" in
  let value c =
    L.linef "readonly %s: %s;" (ts_field ~mode c.config_name) (ts_ty ~mode c.config_ty)
  in
  L.concat
    [
      L.line "declare const configBrand: unique symbol;";
      L.blank;
      L.text
        (Printf.sprintf
           {|/**
 * The configuration values of a deployment: fixed when the system is
 * deployed, the same for every %s, and never persisted.
 */|}
           model.entity_name);
      L.linef "export type %s = {" values_type;
      L.indent ~by:2 (L.concat (List.map value model.configs));
      L.line "};";
      L.blank;
      L.line "/** Configuration values that `configure` checked. */";
      L.linef "export type %s = %s & { readonly [configBrand]: true };" config_type values_type;
      L.blank;
      L.text
        (Printf.sprintf
           {|/** A configuration value that violates its `where`. */
export type ConfigError = { readonly kind: "config"; readonly name: string };

export type ConfigureResult =
  | { readonly ok: true; readonly config: %s }
  | { readonly ok: false; readonly errors: readonly ConfigError[] };
|}
           config_type);
      L.blank;
    ]

let config_error name = Printf.sprintf "{ kind: \"config\", name: %s }" (string_lit name)

(* A branded value can be forged with a cast: its range is checked again *)
let range_check ~mode c =
  match c.config_ty with
  | TNamed ({ named_range = Some _; _ } as n) ->
      push_error_if
        ~cond:(Printf.sprintf "!%s.of(values.%s).ok" n.named_name (ts_field ~mode c.config_name))
        ~item:(config_error c.config_name)
  | TNamed { named_range = None; _ }
  | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TSet _ | TMap _ ->
      L.empty

let where_check ~mode ~model c =
  match c.config_where with
  | Some where ->
      push_error_unless
        ~expr:(Ts_expr.emit_expr ~mode ~model ~params:[] where)
        ~item:(config_error c.config_name)
  | None -> L.empty

let configure_fn ~mode ~(model : model) =
  let config_type = config_type model in
  L.concat
    [
      L.text
        (Printf.sprintf
           {|/**
 * The configuration for `create`, `restore` and `step`, or a `config`
 * error for each value that violates its `where`.
 */
export function configure(values: %sValues): ConfigureResult {|}
           config_type);
      L.indent ~by:2
        (L.concat
           [
             L.linef "const config = { ...values } as %s;" config_type;
             L.line "const errors: ConfigError[] = [];";
             L.blank;
             L.concat (List.map (range_check ~mode) model.configs);
             L.concat (List.map (where_check ~mode ~model) model.configs);
             L.blank;
             L.line "return errors.length === 0 ? { ok: true, config } : { ok: false, errors };";
           ]);
      L.line "}";
      L.blank;
    ]
