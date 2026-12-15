(* The Rust driver: runs a walk through the generated core and prints JSON *)

open Ears.Ast
open Model.Ir
module Trace = Traces.Trace

let rust_string_lit s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (function
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | c when Char.code c < 0x20 || c = '\x7f' -> Printf.bprintf buf "\\u{%x}" (Char.code c)
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

(* --- Rust driver --- *)

let rec rust_lit (spec : spec) ty (v : Trace.value) =
  match (ty, v) with
  | TNamed n, _ -> (
      let base = rust_lit spec n.named_base v in
      match n.named_range with
      | Some _ -> Printf.sprintf "core::%s::try_from(%s).unwrap()" n.named_name base
      | None -> Printf.sprintf "core::%s::from(%s)" n.named_name base)
  | TInt, Trace.VInt n -> Printf.sprintf "%di64" n
  | TBool, Trace.VBool b -> string_of_bool b
  | TString, Trace.VString s -> Printf.sprintf "String::from(%s)" (rust_string_lit s)
  | TState _, Trace.VState s -> Printf.sprintf "core::Status::%s" s
  | TRef alias, Trace.VState s -> Printf.sprintf "core::%sStatus::%s" alias s
  | TEnum e, Trace.VEnum s -> Printf.sprintf "core::%s::%s" e s
  | TSet et, Trace.VSet xs ->
      Printf.sprintf "vec![%s]" (String.concat ", " (List.map (rust_lit spec et) xs))
  | TMap (TEnum e, vt), Trace.VMap kvs ->
      let vals = Ears.Ast.enum_values spec e in
      let elems =
        List.map
          (fun ev ->
            let v = List.assoc (Trace.VEnum ev) kvs in
            rust_lit spec vt v)
          vals
      in
      Printf.sprintf "core::%sMap([%s])" e (String.concat ", " elems)
  | TMap (kt, vt), Trace.VMap kvs ->
      let inserts =
        List.map
          (fun (k, v) ->
            Printf.sprintf "__m.insert(%s, %s);" (rust_lit spec kt k) (rust_lit spec vt v))
          kvs
        |> String.concat " "
      in
      Printf.sprintf "{ let mut __m = std::collections::BTreeMap::new(); %s __m }" inserts
  | _ ->
      invalid_arg
        (Printf.sprintf "Drivers.rust_lit: %s vs %s" (Trace.string_of_value v) (string_of_ty ty))

let rec rust_emit_val (spec : spec) ty expr =
  match ty with
  | TNamed n -> (
      match erase n.named_base with
      | TString -> rust_emit_val spec TString (Printf.sprintf "(%s).as_str()" expr)
      | TInt | TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ ->
          rust_emit_val spec n.named_base (Printf.sprintf "(%s).get()" expr))
  | TInt -> Printf.sprintf "out.push_str(&format!(\"\\\"{}\\\"\", %s));" expr
  | TBool -> Printf.sprintf "out.push_str(if %s { \"true\" } else { \"false\" });" expr
  | TString -> Printf.sprintf "push_json_str(out, &%s);" expr
  | TState _ | TRef _ | TEnum _ -> Printf.sprintf "push_json_str(out, (%s).name());" expr
  | TSet et ->
      Printf.sprintf
        "{ out.push('['); for (i, __e) in (%s).iter().enumerate() { if i > 0 { out.push(','); } %s \
         } out.push(']'); }"
        expr (rust_emit_val spec et "*__e")
  | TMap (TEnum e, vt) ->
      Printf.sprintf
        "{ out.push('['); for (i, &__k) in core::%s::ALL.iter().enumerate() { if i > 0 { \
         out.push(','); } out.push('['); push_json_str(out, __k.name()); out.push(','); let __v = \
         &(%s)[__k]; %s out.push(']'); } out.push(']'); }"
        e expr (rust_emit_val spec vt "*__v")
  | TMap (kt, vt) ->
      let k_expr = match kt with TString -> "__k.as_str()" | _ -> "*__k" in
      let v_expr = match vt with TString -> "__v.as_str()" | _ -> "*__v" in
      Printf.sprintf
        "{ out.push('['); for (i, (__k, __v)) in (%s).iter().enumerate() { if i > 0 { \
         out.push(','); } out.push('['); %s out.push(','); %s out.push(']'); } out.push(']'); }"
        expr (rust_emit_val spec kt k_expr) (rust_emit_val spec vt v_expr)

let rust_prelude buf =
  let add fmt = Printf.bprintf buf fmt in
  add "#[allow(dead_code)]\n#[path = \"core.rs\"]\nmod core;\n\n";
  add "#[allow(dead_code)]\nfn push_json_str(out: &mut String, s: &str) {\n";
  add "    out.push('\"');\n";
  add "    for ch in s.chars() {\n";
  add "        match ch {\n";
  add "            '\"' => out.push_str(\"\\\\\\\"\"),\n";
  add "            '\\\\' => out.push_str(\"\\\\\\\\\"),\n";
  add "            '\\n' => out.push_str(\"\\\\n\"),\n";
  add "            '\\r' => out.push_str(\"\\\\r\"),\n";
  add "            '\\t' => out.push_str(\"\\\\t\"),\n";
  add "            c if (c as u32) < 0x20 => out.push_str(&format!(\"\\\\u{:04x}\", c as u32)),\n";
  add "            c => out.push(c),\n";
  add "        }\n";
  add "    }\n";
  add "    out.push('\"');\n";
  add "}\n\n"

let rust_emit_state (spec : spec) (model : model) buf =
  let add fmt = Printf.bprintf buf fmt in
  let dom = model.domain in
  add
    "#[allow(dead_code, unused_variables)]\nfn emit_state(out: &mut String, s: &core::%sState) {\n"
    dom;
  add "    out.push('{');\n";
  List.iteri
    (fun i (fname, fty) ->
      if i > 0 then add "    out.push(',');\n";
      add "    push_json_str(out, %s); out.push(':');\n" (rust_string_lit fname);
      let expr =
        match fty with
        | TString -> Printf.sprintf "s.%s()" fname
        | TSet _ | TMap _ -> Printf.sprintf "s.%s()" fname
        | _ -> Printf.sprintf "s.%s()" fname
      in
      let emit_str =
        match fty with
        | TSet et ->
            let elem_expr = match et with TString -> "__e.as_str()" | _ -> "*__e" in
            Printf.sprintf
              "{ out.push('['); for (i, __e) in (%s).iter().enumerate() { if i > 0 { \
               out.push(','); } %s } out.push(']'); }"
              expr (rust_emit_val spec et elem_expr)
        | TMap (TEnum e, vt) ->
            let v_expr = match vt with TString -> "__v.as_str()" | _ -> "*__v" in
            Printf.sprintf
              "{ out.push('['); for (i, &__k) in core::%s::ALL.iter().enumerate() { if i > 0 { \
               out.push(','); } out.push('['); push_json_str(out, __k.name()); out.push(','); let \
               __v = &(%s)[__k]; %s out.push(']'); } out.push(']'); }"
              e expr (rust_emit_val spec vt v_expr)
        | _ -> rust_emit_val spec fty expr
      in
      add "    %s\n" emit_str)
    (Ears.Ast.entity_fields spec);
  (* A payload field only in the states that hold it *)
  List.iter
    (fun (fname, fty) ->
      let holders, others =
        List.partition (fun st -> List.mem_assoc fname (Ears.Ast.payload_of spec st)) spec.states
      in
      add "    if let Some(__p) = match s.payload() { %s => Some(%s)%s } {\n"
        (String.concat " | "
           (List.map
              (fun st -> Printf.sprintf "core::%sPayload::%s { %s, .. }" dom st fname)
              holders))
        fname
        (if others = [] then "" else ", _ => None");
      add "        out.push(','); push_json_str(out, %s); out.push(':');\n" (rust_string_lit fname);
      add "        %s\n" (rust_emit_val spec fty "__p");
      add "    }\n")
    (Ears.Ast.payload_fields spec.payloads);
  add "    out.push('}');\n";
  add "}\n\n"

let rust_emit_cmd (spec : spec) (model : model) buf =
  let add fmt = Printf.bprintf buf fmt in
  let dom = model.domain in
  let has_events = model.event_rules <> [] in
  if has_events then (
    add
      "#[allow(unused_variables)]\n\
       fn emit_cmd(out: &mut String, c: &core::%sCommand, next_state: &core::%sState) {\n"
      dom dom;
    if model.commands = [] then add "    match *c {}\n"
    else (
      add "    match c {\n";
      List.iter
        (fun (cs : command_spec) ->
          if cs.cmd_spec_name = "PersistState" && cs.cmd_spec_fields = [] then (
            add "        core::%sCommand::PersistState(st) => {\n" dom;
            add
              "            assert_eq!(st, next_state, \"PersistState payload does not match \
               next_state\");\n";
            add
              "            out.push_str(\"{\\\"name\\\":\\\"PersistState\\\",\\\"args\\\":[]}\");\n";
            add "        }\n")
          else if cs.cmd_spec_fields = [] then
            add
              "        core::%sCommand::%s => { out.push_str(\"{\\\"name\\\":\"); \
               push_json_str(out, %s); out.push_str(\",\\\"args\\\":[]}\"); }\n"
              dom cs.cmd_spec_name
              (rust_string_lit cs.cmd_spec_name)
          else
            let pat = List.map fst cs.cmd_spec_fields |> String.concat ", " in
            add "        core::%sCommand::%s { %s } => {\n" dom cs.cmd_spec_name pat;
            add
              "            out.push_str(\"{\\\"name\\\":\"); push_json_str(out, %s); \
               out.push_str(\",\\\"args\\\":[\");\n"
              (rust_string_lit cs.cmd_spec_name);
            List.iteri
              (fun j (fname, fty) ->
                if j > 0 then add "            out.push(',');\n";
                let expr =
                  match fty with
                  | TString -> Printf.sprintf "%s.as_str()" fname
                  | TSet _ | TMap _ -> fname
                  | _ -> Printf.sprintf "*%s" fname
                in
                let emit_str =
                  match fty with
                  | TSet et ->
                      let elem_expr = match et with TString -> "__e.as_str()" | _ -> "*__e" in
                      Printf.sprintf
                        "{ out.push('['); for (i, __e) in (%s).iter().enumerate() { if i > 0 { \
                         out.push(','); } %s } out.push(']'); }"
                        expr (rust_emit_val spec et elem_expr)
                  | _ -> rust_emit_val spec fty expr
                in
                add "            %s\n" emit_str)
              cs.cmd_spec_fields;
            add "            out.push_str(\"]}\");\n";
            add "        }\n")
        model.commands;
      add "    }\n");
    add "}\n\n")

let rust_walk (spec : spec) (model : model) buf wi (init_state, events) =
  let add fmt = Printf.bprintf buf fmt in
  let dom = model.domain in
  let has_events = model.event_rules <> [] in
  if wi > 0 then add "    out.push(',');\n";
  let init_fields =
    List.filter_map
      (fun (fname, fty) ->
        if fname = model.state_field || starts_empty fty || not (List.mem_assoc fname init_state)
        then None
        else
          let v = List.assoc fname init_state in
          Some (Printf.sprintf "%s: %s" fname (rust_lit spec fty v)))
      spec.fields
    |> String.concat ", "
  in
  add "    {\n";
  add
    "        let mut state = core::create(core::%sInit { %s }).expect(\"walk %d create failed\");\n"
    dom init_fields wi;
  add "        let _ = &mut state;\n";
  add "        out.push('[');\n";
  if has_events then (
    add "        let events = vec![\n";
    List.iter
      (fun (ev : Oracle.event_input) ->
        let ev_sig = Option.get (find_signature ev.ev_name spec.events) in
        match ev_sig.sig_params with
        | [] -> add "            core::%sEvent::%s,\n" dom ev.ev_name
        | ps ->
            let fields_str =
              List.map
                (fun (pname, pty) ->
                  let v = List.assoc pname ev.ev_params in
                  Printf.sprintf "%s: %s" pname (rust_lit spec pty v))
                ps
              |> String.concat ", "
            in
            add "            core::%sEvent::%s { %s },\n" dom ev.ev_name fields_str)
      events;
    add "        ];\n";
    add "        for (si, ev) in events.into_iter().enumerate() {\n";
    add "            if si > 0 { out.push(','); }\n";
    add "            let res = core::step(&state, ev);\n";
    add "            out.push('{');\n";
    add "            match res {\n";
    add "                core::%sOutcome::Transitioned { rule, state: next, commands } => {\n" dom;
    add
      "                    out.push_str(\"\\\"outcome\\\":\\\"transitioned\\\",\\\"rule\\\":\"); \
       push_json_str(&mut out, rule);\n";
    add
      "                    out.push_str(\",\\\"reason\\\":null,\\\"state\\\":\"); emit_state(&mut \
       out, &next);\n";
    add "                    out.push_str(\",\\\"commands\\\":[\");\n";
    add
      "                    for (ci, c) in commands.iter().enumerate() { if ci > 0 { out.push(','); \
       } emit_cmd(&mut out, c, &next); }\n";
    add "                    out.push(']');\n";
    add "                    state = next;\n";
    add "                }\n";
    add "                core::%sOutcome::Rejected { rule, reason, state: next } => {\n" dom;
    add
      "                    out.push_str(\"\\\"outcome\\\":\\\"rejected\\\",\\\"rule\\\":\"); \
       push_json_str(&mut out, rule);\n";
    add "                    out.push_str(\",\\\"reason\\\":\"); push_json_str(&mut out, reason);\n";
    add "                    out.push_str(\",\\\"state\\\":\"); emit_state(&mut out, &next);\n";
    add "                    out.push_str(\",\\\"commands\\\":[]\");\n";
    add "                    state = next;\n";
    add "                }\n";
    add "                core::%sOutcome::Ignored { rule, reason, state: next } => {\n" dom;
    add
      "                    out.push_str(\"\\\"outcome\\\":\\\"ignored\\\",\\\"rule\\\":\"); \
       push_json_str(&mut out, rule);\n";
    add "                    out.push_str(\",\\\"reason\\\":\"); push_json_str(&mut out, reason);\n";
    add "                    out.push_str(\",\\\"state\\\":\"); emit_state(&mut out, &next);\n";
    add "                    out.push_str(\",\\\"commands\\\":[]\");\n";
    add "                    state = next;\n";
    add "                }\n";
    add "                core::%sOutcome::Unhandled { state: next } => {\n" dom;
    add
      "                    \
       out.push_str(\"\\\"outcome\\\":\\\"unhandled\\\",\\\"rule\\\":null,\\\"reason\\\":null,\\\"state\\\":\"); \
       emit_state(&mut out, &next);\n";
    add "                    out.push_str(\",\\\"commands\\\":[]\");\n";
    add "                    state = next;\n";
    add "                }\n";
    add "            }\n";
    add "            out.push('}');\n";
    add "        }\n");
  add "        out.push(']');\n";
  add "    }\n"

let rust_main (spec : spec) (model : model) buf walks =
  let add fmt = Printf.bprintf buf fmt in
  add "fn main() {\n";
  add "    let mut out = String::new();\n";
  add "    out.push('[');\n";
  List.iteri (fun wi walk -> rust_walk spec model buf wi walk) walks;
  add "    out.push(']');\n";
  add "    println!(\"{}\", out);\n";
  add "}\n"

let gen_rust_driver (spec : spec) (model : model)
    (walks : (Oracle.state_vals * Oracle.event_input list) list) : string =
  let buf = Buffer.create 4096 in
  rust_prelude buf;
  rust_emit_state spec model buf;
  rust_emit_cmd spec model buf;
  rust_main spec model buf walks;
  Buffer.contents buf
