open Ears.Ast
open Model.Ir
open Ocaml_syntax
open Ocaml_payload
open Layout
open Ocaml_block

(* --- The value of a field --- *)

(* An expression of type [T option] for [v], the raw value of a field of type [ty] (T), at [path] (a
   string expression): [None] when it cannot be read, after reporting the errors. The text starts at
   column 0 and continues at fixed columns; [nested] shifts it to where an enclosing expression puts
   it. [depth] names the bound variables of nested collections apart. *)

let bad field expected =
  Printf.sprintf "report (Bad_field { field = %s; expected = %S })" field expected

(* A raw key as text, for the path of an entry *)
let rec key_text ty k =
  match ty with
  | TNamed n -> key_text n.named_base k
  | TInt -> Printf.sprintf "string_of_int %s" k
  | TBool -> Printf.sprintf "string_of_bool %s" k
  | TString | TState _ | TRef _ | TEnum _ | TSet _ | TMap _ -> k

let lookup_value ~v ~path ~ty ~of_name =
  block
    [
      Printf.sprintf "(match %s %s with" of_name v;
      row " " "| Some _ as found -> found";
      row " " "| None ->";
      row "     " "%s;" (bad path (string_of_ty ty));
      row "     " "None)";
    ]

let set_value ~v ~path ~depth ~element ty =
  let d = string_of_int (depth + 1) in
  let at = Printf.sprintf "(%s ^ \"[\" ^ string_of_int i%s ^ \"]\")" path d in
  block
    [
      Printf.sprintf "(let ok%s = ref true and out%s = ref [] in" d d;
      row " " "List.iteri";
      row "   " "(fun i%s x%s ->" d d;
      row "     " "match";
      row "       " "%s" (nested (element ("x" ^ d) at));
      row "     " "with";
      row "     " "| Some y%s when List.mem y%s !out%s ->" d d d;
      row "         " "%s;" (bad at (string_of_ty ty ^ " without duplicates"));
      row "         " "ok%s := false" d;
      row "     " "| Some y%s -> out%s := y%s :: !out%s" d d d d;
      row "     " "| None -> ok%s := false)" d;
      row "   " "%s;" v;
      row " " "if !ok%s then Some (List.rev !out%s) else None)" d d;
    ]

let enum_map_value ~v ~path ~depth ~value e ty =
  let d = string_of_int (depth + 1) in
  let at = "path" ^ d in
  block
    [
      Printf.sprintf "(let ok%s = ref true and seen%s = ref [] and slots%s = ref [] in" d d d;
      row " " "List.iter";
      row "   " "(fun (k%s, x%s) ->" d d;
      row "     " "let path%s = %s ^ \"[\" ^ k%s ^ \"]\" in" d path d;
      row "     " "let value%s =" d;
      row "       " "%s" (nested (value ("x" ^ d) at));
      row "     " "in";
      row "     " "match %s.of_name k%s with" e d;
      row "     " "| None ->";
      row "         " "%s;" (bad at e);
      row "         " "ok%s := false" d;
      row "     " "| Some key when List.mem key !seen%s ->" d;
      row "         " "%s;" (bad at (string_of_ty ty ^ " without duplicate keys"));
      row "         " "ok%s := false" d;
      row "     " "| Some key -> (";
      row "         " "seen%s := key :: !seen%s;" d d;
      row "         " "match value%s with" d;
      row "         " "| Some value -> slots%s := (key, value) :: !slots%s" d d;
      row "         " "| None -> ok%s := false))" d;
      row "   " "%s;" v;
      row " " "List.iter";
      row "   " "(fun key ->";
      row "     " "if not (List.mem key !seen%s) then (" d;
      row "       " "report (Missing_field (%s ^ \"[\" ^ %s.name key ^ \"]\"));" path e;
      row "       " "ok%s := false))" d;
      row "   " "%s.all;" e;
      row " " "if !ok%s then Some (%s.make (fun key -> List.assoc key !slots%s)) else None)" d e d;
    ]

let map_value ~v ~path ~depth ~key ~value ~key_ty ty =
  let d = string_of_int (depth + 1) in
  let at = "path" ^ d in
  block
    [
      Printf.sprintf "(let ok%s = ref true and out%s = ref [] in" d d;
      row " " "List.iter";
      row "   " "(fun (k%s, x%s) ->" d d;
      row "     " "let path%s = %s ^ \"[\" ^ %s ^ \"]\" in" d path (key_text key_ty ("k" ^ d));
      row "     " "let key%s =" d;
      row "       " "%s" (nested (key ("k" ^ d) at));
      row "     " "in";
      row "     " "let value%s =" d;
      row "       " "%s" (nested (value ("x" ^ d) at));
      row "     " "in";
      row "     " "match key%s with" d;
      row "     " "| None -> ok%s := false" d;
      row "     " "| Some key when List.mem_assoc key !out%s ->" d;
      row "         " "%s;" (bad at (string_of_ty ty ^ " without duplicate keys"));
      row "         " "ok%s := false" d;
      row "     " "| Some key -> (";
      row "         " "match value%s with" d;
      row "         " "| Some value -> out%s := (key, value) :: !out%s" d d;
      row "         " "| None -> ok%s := false))" d;
      row "   " "%s;" v;
      row " " "if !ok%s then Some (List.rev !out%s) else None)" d d;
    ]

let rec restore_value ~depth ty v path =
  let inner ~depth ty v path = restore_value ~depth ty v path in
  let next = depth + 1 in
  match ty with
  | TInt | TBool | TString -> Printf.sprintf "Some %s" v
  | TNamed n -> named_value n (restore_value ~depth n.named_base v path) (bad path)
  | TState _ | TRef _ | TEnum _ -> lookup_value ~v ~path ~ty ~of_name:(snd (Option.get (naming ty)))
  | TSet t -> set_value ~v ~path ~depth ~element:(inner ~depth:next t) ty
  | TMap (TEnum e, vt) -> enum_map_value ~v ~path ~depth ~value:(inner ~depth:next vt) e ty
  | TMap (kt, vt) ->
      map_value ~v ~path ~depth ~key:(inner ~depth:next kt) ~value:(inner ~depth:next vt) ~key_ty:kt
        ty

(* --- The parser of a raw state --- *)

let path_of f = Printf.sprintf "%S" ("state." ^ f)

let parse_field (f, ty) =
  concat
    [
      linef "let f_%s =" f;
      indent ~by:2
        (concat
           [
             linef "match raw_state.Raw.%s with" f;
             line "| None ->";
             linef "    report (Missing_field %s);" (path_of f);
             line "    None";
             line "| Some value ->";
             indent ~by:4 (text (restore_value ~depth:0 ty "value" (path_of f)));
           ]);
      line "in";
    ]

let parse_status ~(model : model) =
  concat
    [
      linef "let f_%s =" model.state_field;
      indent ~by:2
        (concat
           [
             linef "match raw_state.Raw.%s with" model.state_field;
             line "| None ->";
             linef "    report (Missing_field %s);" (path_of model.state_field);
             line "    None";
             line "| Some tag -> (";
             line "    match status_of_name tag with";
             line "    | Some _ as found -> found";
             line "    | None ->";
             line "        report (Unknown_state tag);";
             line "        None)";
           ]);
      line "in";
    ]

(* A payload is read by the status: its fields are missing or ill-typed only in a state that has
   them. *)
let parse_payload ~(model : model) =
  concat
    [
      line "let f_payload =";
      indent ~by:2
        (concat
           [
             linef "match f_%s with" model.state_field;
             line "| None -> None";
             concat
               (List.map
                  (fun st ->
                    match payload_of model st with
                    | [] ->
                        linef "| Some %s -> Some %s" st (payload_variant ~prefix:"" ~model st [])
                    | fs ->
                        concat
                          [
                            linef "| Some %s ->" st;
                            indent ~by:4
                              (concat
                                 (List.map parse_field fs
                                 @ List.map (fun (f, _) -> linef "let* %s = f_%s in" f f) fs
                                 @ [
                                     linef "Some (%s)"
                                       (payload_variant ~prefix:"" ~model st
                                          (List.map (fun (f, _) -> (f, f)) fs));
                                   ]));
                          ])
                  model.states);
           ]);
      line "in";
    ]

let parse_raw_body ~(model : model) =
  let fields = List.filter (fun (f, _) -> f <> model.state_field) model.fields in
  let fields =
    if has_payloads model then List.filter (fun (f, _) -> not (is_payload_field model f)) fields
    else fields
  in
  let all = (if has_payloads model then "payload" else model.state_field) :: List.map fst fields in
  concat
    [
      parse_status ~model;
      concat (List.map parse_field fields);
      line "let ( let* ) = Option.bind in";
      when_ (has_payloads model) (fun () -> parse_payload ~model);
      concat
        (List.mapi (fun i f -> linef "%slet* %s = f_%s in" (if i = 0 then "(" else " ") f f) all);
      linef " Some { %s })" (String.concat "; " all);
    ]

let raw_fields ~(model : model) =
  concat
    [
      linef "%s : string option;" model.state_field;
      concat
        (List.filter_map
           (fun (f, ty) ->
             if f = model.state_field then None else Some (linef "%s : %s option;" f (raw_ty ty)))
           model.fields);
    ]

let raw_module ~model =
  concat
    [
      line "module Raw = struct";
      line "  type t = {";
      indent ~by:4 (raw_fields ~model);
      line "  }";
      line "end";
    ]

let spec_module ~name ~version ~hash =
  concat
    [
      line "module Spec = struct";
      linef "  let name = %S" name;
      linef "  let version = %d" version;
      linef "  let hash = %S" hash;
      line "end";
    ]
