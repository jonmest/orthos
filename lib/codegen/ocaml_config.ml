open Ears.Ast
open Model.Ir
open Ocaml_syntax
open Ocaml_expr
open Layout

(* A spec's configuration values are fixed when the system is deployed. [configure] checks their
   [where] and builds the [config] record, which the interface makes private, so [create],
   [restore] and [step] (which take it as their last argument) never see unchecked values. Nothing
   persists it. *)

(* Named [_config] where the body does not read it (warning 27 otherwise). *)
let param ~(model : model) ~reads =
  if has_configs model then Printf.sprintf " (%s : config)" (if reads then "config" else "_config")
  else ""

let arg (model : model) = if has_configs model then " config" else ""

let check_errors ~model checked =
  concat
    [
      line "let errors =";
      indent ~by:2
        (concat
           [
             line "List.filter_map";
             indent ~by:2
               (concat
                  [
                    line "(fun (name, holds) -> if holds then None else Some (Config name))";
                    line "[";
                    indent ~by:2
                      (concat
                         (List.map
                            (fun (c, where) ->
                              linef "(%S, %s);" c.config_name (emit_expr ~model ~params:[] where))
                            checked));
                    line "]";
                  ]);
           ]);
      line "in";
    ]

let configure ~(model : model) =
  let names = List.map (fun c -> config_field c.config_name) model.configs in
  let checked =
    List.filter_map (fun c -> Option.map (fun w -> (c, w)) c.config_where) model.configs
  in
  concat
    [
      line "(* The configuration values of a deployment: fixed when the system is";
      linef "   deployed, the same for every %s, and never persisted *)" model.entity_name;
      line "type config = {";
      indent ~by:2
        (concat
           (List.map
              (fun c -> linef "%s : %s;" (config_field c.config_name) (ocaml_ty c.config_ty))
              model.configs));
      line "}";
      blank;
      line "(* A configuration value that violates its [where] *)";
      line "type config_error = Config of string";
      blank;
      line "(* The configuration for [create], [restore] and [step], or an error for";
      line "   each value that violates its [where] *)";
      linef "let configure %s : (config, config_error list) result ="
        (String.concat " "
           (List.map
              (fun c ->
                Printf.sprintf "~(%s : %s)" (config_field c.config_name) (ocaml_ty c.config_ty))
              model.configs));
      indent ~by:2
        (concat
           [
             linef "let config = { %s } in" (String.concat "; " names);
             (match checked with
             | [] -> line "Ok config"
             | _ ->
                 concat
                   [
                     check_errors ~model checked;
                     line "if errors = [] then Ok config else Error errors";
                   ]);
           ]);
      blank;
    ]
