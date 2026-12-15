open Ears.Ast
open Model.Ir
open Ocaml_syntax
open Layout
open Ocaml_block

let event_params (_, rules) =
  match rules with
  | (rule : event_rule) :: _ -> rule.params
  | [] -> invalid_arg "Ocaml_events.event_params: an event without rules"

let event_type ~(model : model) =
  let events = rules_by_event model.event_rules in
  if events = [] then line "type event = NoEvent"
  else
    concat
      [
        line "type event =";
        concat
          (List.map
             (fun ((name, _) as event) ->
               match event_params event with
               | [] -> linef "  | %s" name
               | ps ->
                   linef "  | %s of { %s }" name
                     (String.concat "; "
                        (List.map
                           (fun (pname, pty) -> Printf.sprintf "%s : %s" pname (ocaml_ty pty))
                           ps)))
             events);
      ]

let event_name_function events =
  concat
    [
      line "let event_name = function";
      concat
        (List.map
           (fun ((name, _) as event) ->
             let pattern = match event_params event with [] -> name | _ -> name ^ " _" in
             linef "  | %s -> %S" pattern name)
           events);
    ]

(* --- Parsing a raw value --- *)

(* An expression of type [T option] for [v] (of type [Raw_event.value]) at [path] (a string
   expression), reporting [Event_error.t] values via [report]. The text starts at column 0 and
   continues at fixed columns; [nested] shifts it to where an enclosing expression puts it. [depth]
   names the bound variables of nested collections apart. *)

let bad field expected =
  Printf.sprintf "report (Event_error.Bad_field { field = %s; expected = %S })" field expected

(* The arms of a match on a raw value that are none of the constructor [except] *)
let other_values ~except =
  List.filter (fun c -> c <> except) [ "Int"; "Bool"; "String"; "List"; "Map" ]
  |> List.map (fun c -> Printf.sprintf "Raw_event.%s _" c)
  |> String.concat " | "
  |> fun patterns -> "| " ^ patterns ^ " ->"

(* A match on [v] that gives the value [var] of a [ctor], and reports [expected] otherwise *)
let primitive ~v ~ctor ~var ~path ~expected =
  block
    [
      Printf.sprintf "(match %s with" v;
      row " " "| Raw_event.%s %s -> Some %s" ctor var var;
      row " " "%s" (other_values ~except:ctor);
      row "     " "%s;" (bad path expected);
      row "     " "None)";
    ]

let enum_value ~v ~path e =
  block
    [
      Printf.sprintf "(match %s with" v;
      row " " "| Raw_event.String s -> (";
      row "     " "match %s.of_name s with" e;
      row "     " "| Some _ as found -> found";
      row "     " "| None ->";
      row "         " "report (Event_error.Unknown_enum { field = %s; enum_name = %S; value = s });"
        path e;
      row "         " "None)";
      row " " "%s" (other_values ~except:"String");
      row "     " "%s;" (bad path e);
      row "     " "None)";
    ]

let state_value ~v ~path ~of_name ty =
  block
    [
      Printf.sprintf "(match %s with" v;
      row " " "| Raw_event.String s -> (";
      row "     " "match %s s with" of_name;
      row "     " "| Some _ as found -> found";
      row "     " "| None ->";
      row "         " "report (Event_error.Unknown_state { field = %s; value = s });" path;
      row "         " "None)";
      row " " "%s" (other_values ~except:"String");
      row "     " "%s;" (bad path (string_of_ty ty));
      row "     " "None)";
    ]

let set_value ~v ~path ~depth ~element ty =
  let d = string_of_int (depth + 1) in
  let at = Printf.sprintf "(%s ^ \"[\" ^ string_of_int i%s ^ \"]\")" path d in
  block
    [
      Printf.sprintf "(match %s with" v;
      row " " "| Raw_event.List xs%s ->" d;
      row "     " "let ok%s = ref true and out%s = ref [] in" d d;
      row "     " "List.iteri";
      row "       " "(fun i%s x%s ->" d d;
      row "         " "match";
      row "           " "%s" (nested (element ("x" ^ d) at));
      row "         " "with";
      row "         " "| Some y%s when List.mem y%s !out%s ->" d d d;
      row "             " "%s;" (bad at (string_of_ty ty ^ " without duplicates"));
      row "             " "ok%s := false" d;
      row "         " "| Some y%s -> out%s := y%s :: !out%s" d d d d;
      row "         " "| None -> ok%s := false)" d;
      row "       " "xs%s;" d;
      row "     " "if !ok%s then Some (List.rev !out%s) else None" d d;
      row " " "%s" (other_values ~except:"List");
      row "     " "%s;" (bad path (string_of_ty ty));
      row "     " "None)";
    ]

let enum_map_value ~v ~path ~depth ~value e ty =
  let d = string_of_int (depth + 1) in
  let at = "path" ^ d in
  block
    [
      Printf.sprintf "(match %s with" v;
      row " " "| Raw_event.Map entries%s ->" d;
      row "     " "let ok%s = ref true and seen%s = ref [] and slots%s = ref [] in" d d d;
      row "     " "List.iter";
      row "       " "(fun (k%s, x%s) ->" d d;
      row "         " "match k%s with" d;
      row "         " "| Raw_event.String ks%s -> (" d;
      row "             " "let path%s = %s ^ \"[\" ^ ks%s ^ \"]\" in" d path d;
      row "             " "let value%s =" d;
      row "               " "%s" (nested (value ("x" ^ d) at));
      row "             " "in";
      row "             " "match %s.of_name ks%s with" e d;
      row "             " "| None ->";
      row "                 "
        "report (Event_error.Unknown_enum { field = %s; enum_name = %S; value = ks%s });" at e d;
      row "                 " "ok%s := false" d;
      row "             " "| Some key when List.mem key !seen%s ->" d;
      row "                 " "%s;" (bad at (string_of_ty ty ^ " without duplicate keys"));
      row "                 " "ok%s := false" d;
      row "             " "| Some key -> (";
      row "                 " "seen%s := key :: !seen%s;" d d;
      row "                 " "match value%s with" d;
      row "                 " "| Some value -> slots%s := (key, value) :: !slots%s" d d;
      row "                 " "| None -> ok%s := false))" d;
      row "         " "%s" (other_values ~except:"String");
      row "             " "%s;" (bad path e);
      row "             " "ok%s := false)" d;
      row "       " "entries%s;" d;
      row "     " "List.iter";
      row "       " "(fun key ->";
      row "         " "if not (List.mem key !seen%s) then (" d;
      row "           " "report (Event_error.Missing_field (%s ^ \"[\" ^ %s.name key ^ \"]\"));"
        path e;
      row "           " "ok%s := false))" d;
      row "       " "%s.all;" e;
      row "     " "if !ok%s then Some (%s.make (fun key -> List.assoc key !slots%s)) else None" d e
        d;
      row " " "%s" (other_values ~except:"Map");
      row "     " "%s;" (bad path (string_of_ty ty));
      row "     " "None)";
    ]

let map_value ~v ~path ~depth ~key ~value ty =
  let d = string_of_int (depth + 1) in
  let at = "path" ^ d in
  block
    [
      Printf.sprintf "(match %s with" v;
      row " " "| Raw_event.Map entries%s ->" d;
      row "     " "let ok%s = ref true and out%s = ref [] in" d d;
      row "     " "List.iteri";
      row "       " "(fun i%s (k%s, x%s) ->" d d d;
      row "         " "let path%s = %s ^ \"[\" ^ string_of_int i%s ^ \"]\" in" d path d;
      row "         " "let key%s =" d;
      row "           " "%s" (nested (key ("k" ^ d) at));
      row "         " "in";
      row "         " "let value%s =" d;
      row "           " "%s" (nested (value ("x" ^ d) at));
      row "         " "in";
      row "         " "match key%s with" d;
      row "         " "| None -> ok%s := false" d;
      row "         " "| Some key when List.mem_assoc key !out%s ->" d;
      row "             " "%s;" (bad at (string_of_ty ty ^ " without duplicate keys"));
      row "             " "ok%s := false" d;
      row "         " "| Some key -> (";
      row "             " "match value%s with" d;
      row "             " "| Some value -> out%s := (key, value) :: !out%s" d d;
      row "             " "| None -> ok%s := false))" d;
      row "       " "entries%s;" d;
      row "     " "if !ok%s then Some (List.rev !out%s) else None" d d;
      row " " "%s" (other_values ~except:"Map");
      row "     " "%s;" (bad path (string_of_ty ty));
      row "     " "None)";
    ]

let rec parse_event_value ~depth ty v path =
  let inner ~depth ty v path = parse_event_value ~depth ty v path in
  let next = depth + 1 in
  match ty with
  | TNamed n -> named_value n (parse_event_value ~depth n.named_base v path) (bad path)
  | TInt -> primitive ~v ~ctor:"Int" ~var:"n" ~path ~expected:"Int"
  | TBool -> primitive ~v ~ctor:"Bool" ~var:"b" ~path ~expected:"Bool"
  | TString -> primitive ~v ~ctor:"String" ~var:"s" ~path ~expected:"String"
  | TEnum e -> enum_value ~v ~path e
  | TState _ | TRef _ -> state_value ~v ~path ~of_name:(snd (Option.get (naming ty))) ty
  | TSet t -> set_value ~v ~path ~depth ~element:(inner ~depth:next t) ty
  | TMap (TEnum e, vt) -> enum_map_value ~v ~path ~depth ~value:(inner ~depth:next vt) e ty
  | TMap (kt, vt) ->
      map_value ~v ~path ~depth ~key:(inner ~depth:next kt) ~value:(inner ~depth:next vt) ty

(* --- The parser of raw events --- *)

let parse_parameter (pname, pty) =
  concat
    [
      linef "let p_%s =" pname;
      indent ~by:2
        (concat
           [
             linef "match List.assoc_opt %S raw.Raw_event.fields with" pname;
             line "| None ->";
             linef "    report (Event_error.Missing_field %S);" pname;
             line "    None";
             line "| Some value ->";
             indent ~by:4
               (text (parse_event_value ~depth:0 pty "value" (Printf.sprintf "%S" pname)));
           ]);
      line "in";
    ]

let parse_event_arm ((name, _) as event) =
  match event_params event with
  | [] -> linef "| %S -> Ok %s" name name
  | ps ->
      let names = List.map fst ps in
      concat
        [
          linef "| %S -> (" name;
          indent ~by:4
            (concat
               [
                 line "let errors = ref [] in";
                 line "let report err = errors := err :: !errors in";
                 concat (List.map parse_parameter ps);
                 line "let ( let* ) = Option.bind in";
                 line "let parsed =";
                 indent ~by:2
                   (concat
                      (List.mapi
                         (fun i p -> linef "%slet* %s = p_%s in" (if i = 0 then "(" else " ") p p)
                         names
                      @ [ linef " Some (%s { %s }))" name (String.concat "; " names) ]));
                 line "in";
                 line "match parsed with";
                 line "| Some ev when !errors = [] -> Ok ev";
                 line "| Some _ | None -> Error (List.rev !errors))";
               ]);
        ]

let parse_event ~(model : model) =
  let events = rules_by_event model.event_rules in
  concat
    [
      line "(* Validates raw input into a typed [event], or returns all validation errors *)";
      line "let parse_event (raw : raw_event) : (event, event_error list) result =";
      indent ~by:2
        (if events = [] then line "Error [ Event_error.Unknown_event raw.Raw_event.tag ]"
         else
           concat
             [
               line "match raw.Raw_event.tag with";
               concat (List.map parse_event_arm events);
               line "| tag -> Error [ Event_error.Unknown_event tag ]";
             ]);
      blank;
    ]

let events ~(model : model) =
  concat
    [
      (match rules_by_event model.event_rules with
      | [] -> text Runtime.ocaml_no_events
      | grouped -> concat [ event_type ~model; blank; event_name_function grouped ]);
      blank;
      text Runtime.ocaml_event_input;
      blank;
      parse_event ~model;
    ]
