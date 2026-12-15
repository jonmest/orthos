open Ears.Ast
open Model.Ir
open Ocaml_syntax
open Layout

(* The name of a value, as persisted, and the value with a name. *)
let naming ~name ~of_name values =
  concat
    [
      line "(* The name of a value, as persisted, and the value with a name *)";
      linef "let %s = function %s" name
        (String.concat " | " (List.map (fun v -> Printf.sprintf "%s -> %S" v v) values));
      blank;
      linef "let %s = function %s | _ -> None" of_name
        (String.concat " | " (List.map (fun v -> Printf.sprintf "%S -> Some %s" v v) values));
    ]

let variant_type values =
  concat [ line "type t ="; concat (List.map (fun v -> linef "  | %s" v) values) ]

let status_type states =
  concat
    [
      line "type status =";
      concat (List.map (fun s -> linef "  | %s" s) states);
      blank;
      naming ~name:"status_name" ~of_name:"status_of_name" states;
      blank;
    ]

let sub_machine_module (sub : sub_machine) =
  concat
    [
      linef "(* The status of the %s sub-machine: its value in this core. *)" sub.sub_alias;
      linef "module %s = struct" (status_module sub.sub_alias);
      indent ~by:2
        (concat
           [
             variant_type sub.sub_states;
             blank;
             naming ~name:"name" ~of_name:"of_name" sub.sub_states;
           ]);
      line "end";
      blank;
    ]

(* With one value, [{ m with ... }] would list every field (warning 23). *)
let enum_put ~field values =
  match values with
  | [ v ] -> line (Printf.sprintf "let put _m %s value = { %s = value }" v (field v))
  | _ ->
      concat
        [
          line "let put m key value =";
          line "  match key with";
          concat (List.map (fun v -> linef "  | %s -> { m with %s = value }" v (field v)) values);
        ]

let enum_module (e : enum_decl) =
  let values = e.enum_values and field = map_field in
  concat
    [
      linef "module %s = struct" e.enum_name;
      indent ~by:2
        (concat
           [
             variant_type values;
             blank;
             line "(* Every value, in declaration order *)";
             linef "let all = [ %s ]" (String.concat "; " values);
             blank;
             line "(* A value for every key *)";
             linef "type 'a map = { %s }"
               (String.concat "; " (List.map (fun v -> field v ^ " : 'a") values));
             blank;
             linef "let get m = function %s"
               (String.concat " | "
                  (List.map (fun v -> Printf.sprintf "%s -> m.%s" v (field v)) values));
             blank;
             enum_put ~field values;
             blank;
             linef "let make f = { %s }"
               (String.concat "; "
                  (List.map (fun v -> Printf.sprintf "%s = f %s" (field v) v) values));
             blank;
             naming ~name:"name" ~of_name:"of_name" values;
           ]);
      line "end";
      blank;
    ]

let sub_and_enum_modules ~(model : model) =
  concat (List.map sub_machine_module model.sub_machines @ List.map enum_module model.enums)

(* --- Named types --- *)

(* A named type is a module whose type [t] is private: only [of_int] (or [of_string]) makes a value,
   which checks a range type's range, so no other value of the base (and no value of another named
   type) passes for it. [(x :> int)] reads the base back. [tail] ends the last line, [end]. *)
let named_sig ~tail (n : named) =
  let base = ocaml_ty (erase n.named_base) in
  concat
    [
      linef "(* %s *)" (string_of_named n);
      linef "module %s : sig" n.named_name;
      indent ~by:2
        (concat
           [
             linef "type t = private %s" base;
             blank;
             (match n.named_range with
             | Some _ ->
                 concat
                   [
                     linef
                       "(* [Ok] when the value is in the range of %s, else [Error] with the range \
                        *)"
                       n.named_name;
                     linef "val %s : %s -> (t, string) result" (named_maker n) base;
                   ]
             | None -> linef "val %s : %s -> t" (named_maker n) base);
           ]);
      linef "end%s" tail;
    ]

let int_operand n = if n < 0 then Printf.sprintf "(%d)" n else string_of_int n

let named_maker_definition (n : named) =
  match
    Named.in_range
      ~lo_le:(fun l -> Printf.sprintf "%s <= value" (int_operand l))
      ~le_hi:(fun h -> Printf.sprintf "value <= %s" (int_operand h))
      n
  with
  | Some test ->
      linef "let %s value = if %s then Ok value else Error %S" (named_maker n) test
        (describe_named n)
  | None -> linef "let %s value = value" (named_maker n)

let named_types ~(model : model) =
  concat
    (List.map
       (fun d ->
         let n = d.type_named in
         concat
           [
             named_sig ~tail:" = struct" n;
             indent ~by:2
               (concat
                  [
                    linef "type t = %s" (ocaml_ty (erase n.named_base));
                    blank;
                    named_maker_definition n;
                  ]);
             line "end";
             blank;
           ])
       model.types)

(* --- State --- *)

let payload_body ~(model : model) =
  concat
    [
      line "type t =";
      concat
        (List.map
           (fun st ->
             match payload_of model st with
             | [] -> linef "  | %s" st
             | fs ->
                 linef "  | %s of { %s }" st
                   (String.concat "; " (List.map (fun (f, ty) -> f ^ " : " ^ ocaml_ty ty) fs)))
           model.states);
    ]

let payload_module ~model =
  concat [ line "module Payload = struct"; indent ~by:2 (payload_body ~model); line "end"; blank ]

let status_of_payload ~(model : model) =
  concat
    [
      line "let status (s : state) : status =";
      line "  match s.payload with";
      concat
        (List.map
           (fun st ->
             linef "  | Payload.%s%s -> %s" st (if payload_of model st = [] then "" else " _") st)
           model.states);
      blank;
    ]

(* The fields of the state record besides its status or payload *)
let record_fields (model : model) =
  if has_payloads model then entity_fields model
  else List.filter (fun (name, _) -> name <> model.state_field) model.fields

let state_record ~(model : model) =
  concat
    [
      line "type state = {";
      indent ~by:2
        (concat
           [
             (if has_payloads model then line "payload : Payload.t;" else line "status : status;");
             concat
               (List.map (fun (f, ty) -> linef "%s : %s;" f (ocaml_ty ty)) (record_fields model));
           ]);
      line "}";
      blank;
    ]

(* The state record and its read-only getters (GEN-02). *)
let state_section ~(model : model) =
  concat
    [
      when_ (has_payloads model) (fun () ->
          concat
            [
              line "(* The status, with the fields that exist only in it *)"; payload_module ~model;
            ]);
      state_record ~model;
      (if has_payloads model then
         concat [ status_of_payload ~model; line "let payload (s : state) : Payload.t = s.payload" ]
       else line "let status (s : state) : status = s.status");
      concat
        (List.map
           (fun (f, ty) -> linef "let %s (s : state) : %s = s.%s" f (ocaml_ty ty) f)
           (record_fields model));
      blank;
    ]
