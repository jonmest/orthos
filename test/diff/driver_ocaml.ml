(* The OCaml driver: runs a walk through the generated core and prints JSON *)

open Ears.Ast
open Model.Ir
module Trace = Traces.Trace

let ocaml_keywords =
  [
    "and";
    "as";
    "assert";
    "begin";
    "class";
    "constraint";
    "do";
    "done";
    "downto";
    "else";
    "end";
    "exception";
    "external";
    "false";
    "for";
    "fun";
    "function";
    "functor";
    "if";
    "in";
    "include";
    "inherit";
    "initializer";
    "lazy";
    "let";
    "match";
    "method";
    "module";
    "mutable";
    "new";
    "nonrec";
    "object";
    "of";
    "open";
    "or";
    "private";
    "rec";
    "sig";
    "struct";
    "then";
    "to";
    "true";
    "try";
    "type";
    "val";
    "virtual";
    "when";
    "while";
    "with";
  ]

let ocaml_map_field value =
  let f = String.uncapitalize_ascii value in
  if List.mem f ocaml_keywords then f ^ "_" else f

(* --- OCaml driver --- *)

let rec ocaml_lit (spec : spec) ty (v : Trace.value) =
  match (ty, v) with
  | TNamed n, _ -> (
      let base = ocaml_lit spec n.named_base v in
      let maker =
        match erase n.named_base with
        | TString -> "of_string"
        | TInt | TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> "of_int"
      in
      match n.named_range with
      | Some _ -> Printf.sprintf "(Result.get_ok (Core.%s.%s %s))" n.named_name maker base
      | None -> Printf.sprintf "(Core.%s.%s %s)" n.named_name maker base)
  | TInt, Trace.VInt n -> if n < 0 then Printf.sprintf "(%d)" n else string_of_int n
  | TBool, Trace.VBool b -> string_of_bool b
  | TString, Trace.VString s -> Printf.sprintf "%S" s
  | TState _, Trace.VState s -> Printf.sprintf "Core.%s" s
  | TRef alias, Trace.VState s ->
      Printf.sprintf "Core.%s_status.%s" (String.capitalize_ascii alias) s
  | TEnum e, Trace.VEnum s -> Printf.sprintf "Core.%s.%s" e s
  | TSet et, Trace.VSet xs -> "[" ^ String.concat "; " (List.map (ocaml_lit spec et) xs) ^ "]"
  | TMap (TEnum e, vt), Trace.VMap kvs ->
      let vals = Ears.Ast.enum_values spec e in
      let fields =
        List.map
          (fun ev ->
            let v = List.assoc (Trace.VEnum ev) kvs in
            Printf.sprintf "%s = %s" (ocaml_map_field ev) (ocaml_lit spec vt v))
          vals
      in
      Printf.sprintf "{ Core.%s.%s }" e (String.concat "; " fields)
  | TMap (kt, vt), Trace.VMap kvs ->
      "["
      ^ String.concat "; "
          (List.map
             (fun (k, v) -> Printf.sprintf "(%s, %s)" (ocaml_lit spec kt k) (ocaml_lit spec vt v))
             kvs)
      ^ "]"
  | _ ->
      invalid_arg
        (Printf.sprintf "Drivers.ocaml_lit: %s vs %s" (Trace.string_of_value v) (string_of_ty ty))

let rec ocaml_emit_val (spec : spec) ty expr =
  match ty with
  | TNamed n ->
      ocaml_emit_val spec (erase n.named_base)
        (Printf.sprintf "(%s : Core.%s.t :> %s)" expr n.named_name
           (match erase n.named_base with
           | TString -> "string"
           | TInt | TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> "int"))
  | TInt -> Printf.sprintf "push_json_str buf (string_of_int (%s))" expr
  | TBool -> Printf.sprintf "Buffer.add_string buf (if %s then \"true\" else \"false\")" expr
  | TString -> Printf.sprintf "push_json_str buf (%s)" expr
  | TState _ -> Printf.sprintf "push_json_str buf (Core.status_name (%s))" expr
  | TRef alias ->
      Printf.sprintf "push_json_str buf (Core.%s_status.name (%s))" (String.capitalize_ascii alias)
        expr
  | TEnum e -> Printf.sprintf "push_json_str buf (Core.%s.name (%s))" e expr
  | TSet et ->
      Printf.sprintf
        "(Buffer.add_char buf '['; List.iteri (fun __i __e -> if __i > 0 then Buffer.add_char buf \
         ','; %s) (%s); Buffer.add_char buf ']')"
        (ocaml_emit_val spec et "__e") expr
  | TMap (TEnum e, vt) ->
      Printf.sprintf
        "(Buffer.add_char buf '['; List.iteri (fun __i __k -> if __i > 0 then Buffer.add_char buf \
         ','; Buffer.add_char buf '['; push_json_str buf (Core.%s.name __k); Buffer.add_char buf \
         ','; let __v = Core.%s.get (%s) __k in %s; Buffer.add_char buf ']') Core.%s.all; \
         Buffer.add_char buf ']')"
        e e expr (ocaml_emit_val spec vt "__v") e
  | TMap (kt, vt) ->
      Printf.sprintf
        "(Buffer.add_char buf '['; List.iteri (fun __i (__k, __v) -> if __i > 0 then \
         Buffer.add_char buf ','; Buffer.add_char buf '['; %s; Buffer.add_char buf ','; %s; \
         Buffer.add_char buf ']') (%s); Buffer.add_char buf ']')"
        (ocaml_emit_val spec kt "__k") (ocaml_emit_val spec vt "__v") expr

let ocaml_json_helpers buf =
  let add fmt = Printf.bprintf buf fmt in
  add "let push_json_str buf s =\n";
  add "  Buffer.add_char buf '\"';\n";
  add "  String.iter (function\n";
  add "    | '\"' -> Buffer.add_string buf \"\\\\\\\"\"\n";
  add "    | '\\\\' -> Buffer.add_string buf \"\\\\\\\\\"\n";
  add "    | '\\n' -> Buffer.add_string buf \"\\\\n\"\n";
  add "    | '\\r' -> Buffer.add_string buf \"\\\\r\"\n";
  add "    | '\\t' -> Buffer.add_string buf \"\\\\t\"\n";
  add "    | c when Char.code c < 0x20 -> Printf.bprintf buf \"\\\\u%%04x\" (Char.code c)\n";
  add "    | c -> Buffer.add_char buf c) s;\n";
  add "  Buffer.add_char buf '\"'\n\n"

let ocaml_emit_state (spec : spec) buf =
  let add fmt = Printf.bprintf buf fmt in
  add "let[@warning \"-32\"] emit_state buf (s : Core.state) =\n";
  add "  Buffer.add_char buf '{';\n";
  List.iteri
    (fun i (fname, fty) ->
      if i > 0 then add "  Buffer.add_char buf ',';\n";
      add "  push_json_str buf %S; Buffer.add_char buf ':';\n" fname;
      add "  %s;\n" (ocaml_emit_val spec fty (Printf.sprintf "(Core.%s s)" fname)))
    (Ears.Ast.entity_fields spec);
  (* A payload field only in the states that hold it *)
  List.iter
    (fun (fname, fty) ->
      let holders, others =
        List.partition (fun st -> List.mem_assoc fname (Ears.Ast.payload_of spec st)) spec.states
      in
      let pattern st =
        if Ears.Ast.payload_of spec st = [] then "Core.Payload." ^ st
        else if List.mem st holders then Printf.sprintf "Core.Payload.%s { %s; _ }" st fname
        else Printf.sprintf "Core.Payload.%s _" st
      in
      add "  (match Core.payload s with\n";
      add "  | %s ->\n" (String.concat " | " (List.map pattern holders));
      add "      Buffer.add_char buf ','; push_json_str buf %S; Buffer.add_char buf ':'; %s\n" fname
        (ocaml_emit_val spec fty fname);
      if others <> [] then add "  | %s -> ());\n" (String.concat " | " (List.map pattern others))
      else add "  );\n")
    (Ears.Ast.payload_fields spec.payloads);
  add "  Buffer.add_char buf '}'\n\n"

let ocaml_emit_cmd (spec : spec) (model : model) buf =
  let add fmt = Printf.bprintf buf fmt in
  let has_events = model.event_rules <> [] in
  if has_events then (
    add "let[@warning \"-32\"] emit_cmd buf (c : Core.command) (next_state : Core.state) =\n";
    add "  ignore next_state;\n";
    if model.commands = [] then add "  ignore (buf, c, next_state)\n\n"
    else (
      add "  match c with\n";
      List.iter
        (fun (cs : command_spec) ->
          if cs.cmd_spec_name = "PersistState" && cs.cmd_spec_fields = [] then (
            add "  | Core.PersistState st ->\n";
            add
              "      if st <> next_state then failwith \"PersistState payload does not match \
               next_state\";\n";
            add
              "      Buffer.add_string buf \"{\\\"name\\\":\\\"PersistState\\\",\\\"args\\\":[]}\"\n")
          else if cs.cmd_spec_fields = [] then
            add
              "  | Core.%s -> Buffer.add_string buf \"{\\\"name\\\":\"; push_json_str buf %S; \
               Buffer.add_string buf \",\\\"args\\\":[]}\"\n"
              cs.cmd_spec_name cs.cmd_spec_name
          else
            let pat = List.map fst cs.cmd_spec_fields |> String.concat "; " in
            add "  | Core.%s { %s } ->\n" cs.cmd_spec_name pat;
            add
              "      Buffer.add_string buf \"{\\\"name\\\":\"; push_json_str buf %S; \
               Buffer.add_string buf \",\\\"args\\\":[\";\n"
              cs.cmd_spec_name;
            List.iteri
              (fun j (fname, fty) ->
                if j > 0 then add "      Buffer.add_char buf ',';\n";
                add "      %s;\n" (ocaml_emit_val spec fty fname))
              cs.cmd_spec_fields;
            add "      Buffer.add_string buf \"]}\"\n")
        model.commands;
      add "\n"))

let ocaml_walk (spec : spec) (model : model) buf wi (init_state, events) =
  let add fmt = Printf.bprintf buf fmt in
  let has_events = model.event_rules <> [] in
  if wi > 0 then add "  Buffer.add_char buf ',';\n";
  let init_args =
    List.filter_map
      (fun (fname, fty) ->
        if fname = model.state_field || starts_empty fty || not (List.mem_assoc fname init_state)
        then None
        else
          let v = List.assoc fname init_state in
          Some (Printf.sprintf "~%s:(%s)" fname (ocaml_lit spec fty v)))
      spec.fields
  in
  let create_call =
    match init_args with [] -> "Core.create ()" | args -> "Core.create " ^ String.concat " " args
  in
  add "  (\n";
  add "    let init = match %s with Ok s -> s | Error _ -> failwith \"walk %d create failed\" in\n"
    create_call wi;
  add "    Buffer.add_char buf '[';\n";
  if has_events then (
    add "    let events : Core.event list = [\n";
    List.iter
      (fun (ev : Oracle.event_input) ->
        let ev_sig = Option.get (find_signature ev.ev_name spec.events) in
        match ev_sig.sig_params with
        | [] -> add "      Core.%s;\n" ev.ev_name
        | ps ->
            let fields_str =
              List.map
                (fun (pname, pty) ->
                  let v = List.assoc pname ev.ev_params in
                  Printf.sprintf "%s = %s" pname (ocaml_lit spec pty v))
                ps
              |> String.concat "; "
            in
            add "      Core.%s { %s };\n" ev.ev_name fields_str)
      events;
    add "    ] in\n";
    add "    let state = ref init in\n";
    add "    List.iteri (fun si ev ->\n";
    add "      if si > 0 then Buffer.add_char buf ',';\n";
    add "      Buffer.add_char buf '{';\n";
    add "      (match Core.step !state ev with\n";
    add "      | Core.Transitioned { rule; state = next; commands } ->\n";
    add
      "          Buffer.add_string buf \"\\\"outcome\\\":\\\"transitioned\\\",\\\"rule\\\":\"; \
       push_json_str buf rule;\n";
    add
      "          Buffer.add_string buf \",\\\"reason\\\":null,\\\"state\\\":\"; emit_state buf next;\n";
    add "          Buffer.add_string buf \",\\\"commands\\\":[\";\n";
    add
      "          List.iteri (fun ci c -> if ci > 0 then Buffer.add_char buf ','; emit_cmd buf c \
       next) commands;\n";
    add "          Buffer.add_char buf ']';\n";
    add "          state := next\n";
    add "      | Core.Rejected { rule; reason; state = next } ->\n";
    add
      "          Buffer.add_string buf \"\\\"outcome\\\":\\\"rejected\\\",\\\"rule\\\":\"; \
       push_json_str buf rule;\n";
    add "          Buffer.add_string buf \",\\\"reason\\\":\"; push_json_str buf reason;\n";
    add "          Buffer.add_string buf \",\\\"state\\\":\"; emit_state buf next;\n";
    add "          Buffer.add_string buf \",\\\"commands\\\":[]\";\n";
    add "          state := next\n";
    add "      | Core.Ignored { rule; reason; state = next } ->\n";
    add
      "          Buffer.add_string buf \"\\\"outcome\\\":\\\"ignored\\\",\\\"rule\\\":\"; \
       push_json_str buf rule;\n";
    add "          Buffer.add_string buf \",\\\"reason\\\":\"; push_json_str buf reason;\n";
    add "          Buffer.add_string buf \",\\\"state\\\":\"; emit_state buf next;\n";
    add "          Buffer.add_string buf \",\\\"commands\\\":[]\";\n";
    add "          state := next\n";
    add "      | Core.Unhandled { state = next } ->\n";
    add
      "          Buffer.add_string buf \
       \"\\\"outcome\\\":\\\"unhandled\\\",\\\"rule\\\":null,\\\"reason\\\":null,\\\"state\\\":\"; \
       emit_state buf next;\n";
    add "          Buffer.add_string buf \",\\\"commands\\\":[]\";\n";
    add "          state := next);\n";
    add "      Buffer.add_char buf '}') events;\n")
  else add "    ignore init;\n";
  add "    Buffer.add_char buf ']'\n";
  add "  );\n"

let ocaml_main (spec : spec) (model : model) buf walks =
  let add fmt = Printf.bprintf buf fmt in
  add "let () =\n";
  add "  let buf = Buffer.create 4096 in\n";
  add "  Buffer.add_char buf '[';\n";
  List.iteri (fun wi walk -> ocaml_walk spec model buf wi walk) walks;
  add "  Buffer.add_char buf ']';\n";
  add "  print_endline (Buffer.contents buf)\n"

let gen_ocaml_driver (spec : spec) (model : model)
    (walks : (Oracle.state_vals * Oracle.event_input list) list) : string =
  let buf = Buffer.create 4096 in
  ocaml_json_helpers buf;
  ocaml_emit_state spec buf;
  ocaml_emit_cmd spec model buf;
  ocaml_main spec model buf walks;
  Buffer.contents buf
