(* Generates, compiles, and runs minimal drivers for the TypeScript, Rust,
   and OCaml cores, parsing their canonical JSON output into Oracle.step_record
   lists. Missing toolchains are reported as [Skipped] rather than failing. *)

open Ears.Ast
open Model.Ir
module Trace = Traces.Trace

type target = Ts | Rust | Ocaml
type run_result = Ran of Oracle.step_record list list | Skipped of string | Failed of string

let target_name = function Ts -> "TypeScript" | Rust -> "Rust" | Ocaml -> "OCaml"

(* --- Process execution helpers --- *)

let read_all ic =
  let buf = Buffer.create 4096 in
  let tmp = Bytes.create 4096 in
  let rec loop () =
    let n = input ic tmp 0 4096 in
    if n = 0 then Buffer.contents buf
    else (
      Buffer.add_subbytes buf tmp 0 n;
      loop ())
  in
  loop ()

let write_file path content =
  let oc = open_out path in
  Fun.protect ~finally:(fun () -> close_out oc) (fun () -> output_string oc content)

let run_cmd cmd =
  let ic = Unix.open_process_in cmd in
  let out = read_all ic in
  let status = Unix.close_process_in ic in
  match status with
  | Unix.WEXITED 0 -> Ok out
  | Unix.WEXITED code -> Error (Printf.sprintf "command exited %d: %s\n%s" code cmd out)
  | Unix.WSIGNALED sig_ -> Error (Printf.sprintf "command killed by signal %d: %s\n%s" sig_ cmd out)
  | Unix.WSTOPPED sig_ -> Error (Printf.sprintf "command stopped by signal %d: %s\n%s" sig_ cmd out)

let have_tool name =
  match run_cmd (Printf.sprintf "command -v %s >/dev/null 2>&1" name) with
  | Ok _ -> true
  | Error _ -> false

let have_node_ts =
  lazy
    (have_tool "node"
    &&
    match
      run_cmd "node -e 'process.exit(process.features && process.features.typescript ? 0 : 1)'"
    with
    | Ok _ -> true
    | Error _ -> false)

let have_rustc = lazy (have_tool "rustc")
let have_ocamlfind = lazy (have_tool "ocamlfind")

let make_temp_dir prefix =
  let base = Filename.get_temp_dir_name () in
  let rec attempt n =
    let path = Filename.concat base (Printf.sprintf "%s_%d_%d" prefix (Unix.getpid ()) n) in
    try
      Unix.mkdir path 0o700;
      path
    with Unix.Unix_error (Unix.EEXIST, _, _) -> attempt (n + 1)
  in
  attempt 0

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path

let with_temp_dir prefix f =
  let dir = make_temp_dir prefix in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () -> f dir)

(* --- Parsing canonical JSON output from drivers --- *)

let rec parse_json_value (spec : spec) ty (j : Yojson.Basic.t) : Trace.value =
  match (ty, j) with
  | TInt, `String s -> Trace.VInt (int_of_string s)
  | TInt, `Int n -> Trace.VInt n
  | TBool, `Bool b -> Trace.VBool b
  | TString, `String s -> Trace.VString s
  | (TState _ | TRef _), `String s -> Trace.VState s
  | TEnum _, `String s -> Trace.VEnum s
  | TSet et, `List xs -> Trace.VSet (List.map (parse_json_value spec et) xs)
  | TNamed n, _ -> parse_json_value spec n.named_base j
  | TMap (kt, vt), `List pairs ->
      Trace.VMap
        (List.map
           (function
             | `List [ kj; vj ] -> (parse_json_value spec kt kj, parse_json_value spec vt vj)
             | other ->
                 invalid_arg
                   ("Drivers.parse_json_value: expected [k,v] pair, got "
                  ^ Yojson.Basic.to_string other))
           pairs)
  | _ ->
      invalid_arg
        (Printf.sprintf "Drivers.parse_json_value: unexpected %s for %s" (Yojson.Basic.to_string j)
           (string_of_ty ty))

let parse_step_record (spec : spec) (j : Yojson.Basic.t) : Oracle.step_record =
  let open Yojson.Basic.Util in
  let outcome =
    match j |> member "outcome" |> to_string with
    | "transitioned" -> Oracle.Transitioned { rule = j |> member "rule" |> to_string }
    | "rejected" ->
        Oracle.Rejected
          {
            rule = j |> member "rule" |> to_string;
            reason = Some (j |> member "reason" |> to_string);
          }
    | "ignored" ->
        Oracle.Ignored
          {
            rule = j |> member "rule" |> to_string;
            reason = Some (j |> member "reason" |> to_string);
          }
    | "unhandled" -> Oracle.Unhandled
    | other -> invalid_arg ("Drivers.parse_step_record: unknown outcome " ^ other)
  in
  let st_obj = j |> member "state" in
  let state =
    let status =
      (state_field, parse_json_value spec (TState spec.domain) (st_obj |> member state_field))
    in
    List.map
      (fun (fname, fty) -> (fname, parse_json_value spec fty (st_obj |> member fname)))
      (Oracle.fields_of spec [ status ])
    |> Oracle.canonical_state spec
  in
  let commands =
    j |> member "commands" |> to_list
    |> List.map (fun cj ->
        let name = cj |> member "name" |> to_string in
        let arg_tys =
          match find_signature name spec.commands with
          | Some s -> List.map snd s.sig_params
          | None -> []
        in
        let args_json = cj |> member "args" |> to_list in
        let args =
          List.map2 (fun ty aj -> parse_json_value spec ty aj |> Trace.canonical) arg_tys args_json
        in
        { Oracle.cmd_name = name; cmd_args = args })
  in
  { Oracle.outcome; state; commands }

let parse_walks_json (spec : spec) (raw : string) : (Oracle.step_record list list, string) result =
  try
    let open Yojson.Basic.Util in
    let walks =
      Yojson.Basic.from_string raw |> to_list
      |> List.map (fun wj -> wj |> to_list |> List.map (parse_step_record spec))
    in
    Ok walks
  with exn ->
    Error
      (Printf.sprintf "Failed to parse driver JSON: %s\nRaw output:\n%s" (Printexc.to_string exn)
         raw)

(* --- Helpers shared by driver generators --- *)

let safe_ts_field name = if name = "tag" then "tag_" else name

(* --- TypeScript driver --- *)

let rec ts_lit (spec : spec) ty (v : Trace.value) =
  match (ty, v) with
  | TNamed n, _ ->
      Printf.sprintf "(%s as import(\"./core.ts\").%s)" (ts_lit spec n.named_base v) n.named_name
  | TInt, Trace.VInt n -> if n < 0 then Printf.sprintf "(%dn)" n else Printf.sprintf "%dn" n
  | TBool, Trace.VBool b -> string_of_bool b
  | TString, Trace.VString s -> Yojson.Basic.to_string (`String s)
  | (TState _ | TRef _), Trace.VState s -> Yojson.Basic.to_string (`String s)
  | TEnum _, Trace.VEnum s -> Yojson.Basic.to_string (`String s)
  | TSet et, Trace.VSet xs -> "[" ^ String.concat ", " (List.map (ts_lit spec et) xs) ^ "]"
  | TMap (_, vt), Trace.VMap kvs ->
      let entry (k, v) =
        let ks =
          match k with
          | Trace.VInt n -> Yojson.Basic.to_string (`String (string_of_int n))
          | Trace.VBool b -> Yojson.Basic.to_string (`String (string_of_bool b))
          | Trace.VString s | Trace.VState s | Trace.VEnum s -> Yojson.Basic.to_string (`String s)
          | Trace.VSet _ | Trace.VMap _ -> invalid_arg "Drivers.ts_lit: collection map key"
        in
        Printf.sprintf "%s: %s" ks (ts_lit spec vt v)
      in
      "{ " ^ String.concat ", " (List.map entry kvs) ^ " }"
  | _ ->
      invalid_arg
        (Printf.sprintf "Drivers.ts_lit: %s vs %s" (Trace.string_of_value v) (string_of_ty ty))

let rec ts_encode_expr ty expr =
  match ty with
  | TNamed n -> ts_encode_expr n.named_base expr
  | TInt -> Printf.sprintf "String(%s)" expr
  | TBool | TString | TState _ | TRef _ | TEnum _ -> expr
  | TSet et -> Printf.sprintf "(%s).map((__e) => %s)" expr (ts_encode_expr et "__e")
  | TMap (kt, vt) ->
      let key_enc =
        match erase kt with
        | TInt -> "__k"
        | TNamed _ -> "__k"
        | TBool -> "(__k === \"true\")"
        | TString | TState _ | TRef _ | TEnum _ -> "__k"
        | TSet _ | TMap _ -> "__k"
      in
      Printf.sprintf "Object.entries(%s).map(([__k, __v]) => [%s, %s])" expr key_enc
        (ts_encode_expr vt "__v")

let gen_ts_driver (spec : spec) (model : model)
    (walks : (Oracle.state_vals * Oracle.event_input list) list) : string =
  let buf = Buffer.create 4096 in
  let add fmt = Printf.bprintf buf fmt in
  let has_events = model.event_rules <> [] in
  add "import { create%s } from \"./core.ts\";\n\n" (if has_events then ", step" else "");
  (* State encoder *)
  add "function encState(s: any): any {\n  return {\n";
  List.iter
    (fun (fname, fty) ->
      if fname = model.state_field then add "    %S: s.tag,\n" fname
      else
        let ts_f = safe_ts_field fname in
        if Ears.Ast.is_payload_field spec fname then
          (* Only in the states that hold it *)
          add "    ...(%S in s ? { %S: %s } : {}),\n" ts_f fname (ts_encode_expr fty ("s." ^ ts_f))
        else add "    %S: %s,\n" fname (ts_encode_expr fty ("s." ^ ts_f)))
    spec.fields;
  add "  };\n}\n\n";
  (* Command encoder *)
  add "function encCmd(c: any, nextState: any): any {\n";
  add "  switch (c.tag) {\n";
  List.iter
    (fun (cs : command_spec) ->
      if cs.cmd_spec_name = "PersistState" && cs.cmd_spec_fields = [] then (
        add "    case \"PersistState\": {\n";
        add
          "      if (JSON.stringify(encState(c.state)) !== JSON.stringify(encState(nextState))) {\n";
        add "        throw new Error(\"PersistState payload does not match nextState\");\n";
        add "      }\n";
        add "      return { name: \"PersistState\", args: [] };\n";
        add "    }\n")
      else
        let args =
          List.map
            (fun (fname, fty) -> ts_encode_expr fty ("c." ^ safe_ts_field fname))
            cs.cmd_spec_fields
          |> String.concat ", "
        in
        add "    case %S: return { name: %S, args: [%s] };\n" cs.cmd_spec_name cs.cmd_spec_name args)
    model.commands;
  add "    default: throw new Error(\"unknown command: \" + c.tag);\n";
  add "  }\n}\n\n";
  (* Run walks *)
  add "const allWalks: any[] = [];\n";
  List.iteri
    (fun wi (init_state, events) ->
      let init_fields =
        List.filter_map
          (fun (fname, fty) ->
            if
              fname = model.state_field || starts_empty fty || not (List.mem_assoc fname init_state)
            then None
            else
              let v = List.assoc fname init_state in
              Some (Printf.sprintf "%s: %s" (safe_ts_field fname) (ts_lit spec fty v)))
          spec.fields
        |> String.concat ", "
      in
      add "{\n";
      add "  const created = create({ %s });\n" init_fields;
      add
        "  if (!created.ok) throw new Error(\"walk %d create failed: \" + \
         JSON.stringify(created.errors));\n"
        wi;
      add "  let state: any = created.state;\n";
      add "  const out: any[] = [];\n";
      if has_events then (
        add "  const events: any[] = [\n";
        List.iter
          (fun (ev : Oracle.event_input) ->
            let ev_sig = Option.get (find_signature ev.ev_name spec.events) in
            let ps =
              List.map
                (fun (pname, pty) ->
                  let v = List.assoc pname ev.ev_params in
                  Printf.sprintf "%s: %s" (safe_ts_field pname) (ts_lit spec pty v))
                ev_sig.sig_params
            in
            let fields_str = String.concat ", " (Printf.sprintf "tag: %S" ev.ev_name :: ps) in
            add "    { %s },\n" fields_str)
          events;
        add "  ];\n";
        add "  for (const ev of events) {\n";
        add "    const r: any = step(state, ev);\n";
        add "    state = r.state;\n";
        add "    out.push({\n";
        add "      outcome: r.outcome,\n";
        add "      rule: r.rule ?? null,\n";
        add "      reason: r.reason ?? null,\n";
        add "      state: encState(r.state),\n";
        add
          "      commands: r.outcome === \"transitioned\" ? r.commands.map((c: any) => encCmd(c, \
           r.state)) : [],\n";
        add "    });\n";
        add "  }\n");
      add "  allWalks.push(out);\n";
      add "}\n")
    walks;
  add "console.log(JSON.stringify(allWalks));\n";
  Buffer.contents buf

let run_ts (spec : spec) (model : model) walks : run_result =
  if not (Lazy.force have_node_ts) then Skipped "node with TypeScript type stripping not available"
  else
    with_temp_dir "orthos_diff_ts" (fun dir ->
        write_file (Filename.concat dir "package.json") "{ \"type\": \"module\" }\n";
        let core_src = Codegen.Ts.generate model in
        write_file (Filename.concat dir "core.ts") core_src;
        let driver_src = gen_ts_driver spec model walks in
        let driver_path = Filename.concat dir "driver.ts" in
        write_file driver_path driver_src;
        match run_cmd (Printf.sprintf "node %s 2>&1" (Filename.quote driver_path)) with
        | Error msg -> Failed ("TS run failed: " ^ msg)
        | Ok raw -> (
            match parse_walks_json spec raw with
            | Ok res -> Ran res
            | Error msg -> Failed ("TS " ^ msg)))

let run_rust (spec : spec) (model : model) walks : run_result =
  if not (Lazy.force have_rustc) then Skipped "rustc not available"
  else
    with_temp_dir "orthos_diff_rs" (fun dir ->
        let core_src = Codegen.Rust.generate model in
        write_file (Filename.concat dir "core.rs") core_src;
        let driver_src = Driver_rust.gen_rust_driver spec model walks in
        let driver_path = Filename.concat dir "driver.rs" in
        let exe_path = Filename.concat dir "driver" in
        write_file driver_path driver_src;
        match
          run_cmd
            (Printf.sprintf "rustc --edition 2021 -D warnings -o %s %s 2>&1"
               (Filename.quote exe_path) (Filename.quote driver_path))
        with
        | Error msg -> Failed ("Rust compile failed: " ^ msg)
        | Ok _ -> (
            match run_cmd (Printf.sprintf "%s 2>&1" (Filename.quote exe_path)) with
            | Error msg -> Failed ("Rust run failed: " ^ msg)
            | Ok raw -> (
                match parse_walks_json spec raw with
                | Ok res -> Ran res
                | Error msg -> Failed ("Rust " ^ msg))))

let run_ocaml (spec : spec) (model : model) walks : run_result =
  if not (Lazy.force have_ocamlfind) then Skipped "ocamlfind not available"
  else
    with_temp_dir "orthos_diff_ml" (fun dir ->
        let core_src = Codegen.Ocaml.generate model in
        let core_mli = Codegen.Ocaml.generate_mli model in
        let core_path = Filename.concat dir "core.ml" in
        let core_mli_path = Filename.concat dir "core.mli" in
        let driver_path = Filename.concat dir "driver.ml" in
        let exe_path = Filename.concat dir "driver.exe" in
        write_file core_mli_path core_mli;
        write_file core_path core_src;
        write_file driver_path (Driver_ocaml.gen_ocaml_driver spec model walks);
        let flags = "-w +a-70 -warn-error +a -strict-sequence" in
        match
          run_cmd
            (Printf.sprintf
               "cd %s && ocamlfind ocamlopt %s -c core.mli 2>&1 && ocamlfind ocamlopt %s -c \
                core.ml 2>&1 && ocamlfind ocamlopt %s -c driver.ml 2>&1 && ocamlfind ocamlopt %s \
                -o driver.exe core.cmx driver.cmx 2>&1"
               (Filename.quote dir) flags flags flags flags)
        with
        | Error msg -> Failed ("OCaml compile failed: " ^ msg)
        | Ok _ -> (
            match run_cmd (Printf.sprintf "%s 2>&1" (Filename.quote exe_path)) with
            | Error msg -> Failed ("OCaml run failed: " ^ msg)
            | Ok raw -> (
                match parse_walks_json spec raw with
                | Ok res -> Ran res
                | Error msg -> Failed ("OCaml " ^ msg))))

let run_target (spec : spec) (model : model) walks = function
  | Ts -> run_ts spec model walks
  | Rust -> run_rust spec model walks
  | Ocaml -> run_ocaml spec model walks
