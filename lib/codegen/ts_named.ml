open Ears.Ast
open Model.Ir
open Ts_syntax
module L = Layout

(* A named type is a branded type: a value of its base that only the
   type's [of] makes, so no other value of the base (and no value of
   another named type) passes for it. [of] checks a range type's range and
   returns a result; generated code builds values of a range type only
   where lint proved them in range, through [unwrapChecked]. *)

let named_type ~mode (d : type_decl) =
  let n = d.type_named in
  let name = n.named_name and base = ts_ty ~mode n.named_base in
  let of_fn =
    match
      Named.in_range
        ~lo_le:(fun l -> Printf.sprintf "%s <= value" (int_lit ~mode l))
        ~le_hi:(fun h -> Printf.sprintf "value <= %s" (int_lit ~mode h))
        n
    with
    | Some test ->
        L.text
          (Printf.sprintf
             {|/** `value` when it is in the range of %s, or the range it should have been in. */
of(value: %s): { readonly ok: true; readonly value: %s } | { readonly ok: false; readonly expected: string } {
  return %s ? { ok: true, value: value as %s } : { ok: false, expected: %s };
},|}
             name base name test name
             (string_lit (describe_named n)))
    | None ->
        L.text
          (Printf.sprintf
             {|/** `value`, typed as %s. */
of(value: %s): { readonly ok: true; readonly value: %s } {
  return { ok: true, value: value as %s };
},|}
             name base name name)
  in
  L.concat
    [
      L.linef "declare const brand%s: unique symbol;" name;
      L.blank;
      L.linef "/** `%s`: a value only `%s.of` makes. */" (string_of_named n) name;
      L.linef "export type %s = %s & { readonly [brand%s]: true };" name base name;
      L.blank;
      L.linef "export const %s = {" name;
      L.indent ~by:2 of_fn;
      L.line "} as const;";
      L.blank;
    ]

let named_types ~mode ~(model : model) = L.concat (List.map (named_type ~mode) model.types)
