open Mcp_args

let spec_properties =
  [
    ( "spec_path",
      `Assoc
        [
          ("type", `String "string");
          ( "description",
            `String
              "Path to an .orthos spec file. Use this for specs that import other specs: imports \
               resolve relative to the file." );
        ] );
    ( "spec_source",
      `Assoc
        [
          ("type", `String "string");
          ( "description",
            `String
              "The spec text itself, for a draft that is not saved yet. Give exactly one of \
               spec_path and spec_source. Inline specs cannot use imports." );
        ] );
    ( "name",
      `Assoc
        [
          ("type", `String "string");
          ( "description",
            `String
              "With spec_source: the file name (without extension) to report findings under, and \
               the name of generated files. Default: spec." );
        ] );
  ]

let int_property description =
  `Assoc [ ("type", `String "integer"); ("minimum", `Int 0); ("description", `String description) ]

let string_property description =
  `Assoc [ ("type", `String "string"); ("description", `String description) ]

let bool_property description =
  `Assoc [ ("type", `String "boolean"); ("description", `String description) ]

let schema ?(required = []) properties =
  `Assoc
    [
      ("type", `String "object");
      ("properties", `Assoc properties);
      ("required", `List (List.map (fun s -> `String s) required));
    ]

let depth_property =
  ( "depth",
    int_property
      "Bounded model checking depth: paths of up to this many steps from the initial states are \
       searched. Default 8. 0 turns the search off (faster, weaker evidence). Raise it to look for \
       violations behind longer paths." )

let timeout_property =
  ( "timeout_seconds",
    int_property
      (Printf.sprintf
         "Wall-clock limit for the whole run, in seconds (default %d). Unbounded proofs get at \
          most half of it (they stop early and the rules they did not reach stay bounded). The run \
          is killed and an error returned when it is exceeded; lower depth or simplify the spec if \
          the checks are too slow."
         default_timeout_seconds) )

(* The spec arguments of a tool that takes two specs, [old_...] and [new_...] *)
let version_properties =
  let version prefix what =
    List.map
      (fun (name, property) ->
        let property =
          match property with
          | `Assoc fields ->
              `Assoc
                (List.map
                   (function
                     | "description", `String d -> ("description", `String (what ^ ". " ^ d))
                     | field -> field)
                   fields)
          | other -> other
        in
        (prefix ^ name, property))
      spec_properties
  in
  version "old_" "The spec before the change" @ version "new_" "The spec after the change"
