type check_status = Not_checked | Verified | Failed of string

type written_obligation = {
  name : string;
  rel_path : string;
  sha256 : string;
  check : check_status;
}

type written_rule = {
  rule_id : string;
  method_name : string option;
  lemmas : string list;
  obligations : written_obligation list;
  unproved_reason : string option;
}

type report = {
  domain : string;
  spec_hash : string;
  out_dir : string;
  checker : string option;
  rules : written_rule list;
}

let rec mkdir_p dir =
  if dir = "" || dir = "." || dir = "/" then ()
  else if Sys.file_exists dir then ()
  else (
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let sanitize_dir s =
  String.map
    (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' -> c | _ -> '_')
    s

let check_to_json = function
  | Not_checked -> `String "not-checked"
  | Verified -> `String "verified"
  | Failed msg -> `Assoc [ ("status", `String "failed"); ("error", `String msg) ]

let to_json (r : report) : Yojson.Safe.t =
  `Assoc
    [
      ("schema_version", `Int 1);
      ("domain", `String r.domain);
      ("spec_hash", `String r.spec_hash);
      ("checker", match r.checker with None -> `Null | Some c -> `String c);
      ( "rules",
        `List
          (List.map
             (fun (rule : written_rule) ->
               `Assoc
                 [
                   ("rule_id", `String rule.rule_id);
                   ( "status",
                     `String
                       (match rule.unproved_reason with None -> "proved" | Some _ -> "unproved") );
                   ("method", match rule.method_name with None -> `Null | Some m -> `String m);
                   ("lemmas", Json_util.string_list rule.lemmas);
                   ( "unproved_reason",
                     match rule.unproved_reason with None -> `Null | Some s -> `String s );
                   ( "obligations",
                     `List
                       (List.map
                          (fun (o : written_obligation) ->
                            `Assoc
                              [
                                ("name", `String o.name);
                                ("path", `String o.rel_path);
                                ("sha256", `String o.sha256);
                                ("check", check_to_json o.check);
                              ])
                          rule.obligations) );
                 ])
             r.rules) );
    ]

(* Every rule was proved (whether or not the obligations were checked by an
   external solver). *)
let all_proved (r : report) =
  List.for_all (fun (rule : written_rule) -> Option.is_none rule.unproved_reason) r.rules

(* Every obligation was proved *and* checked: an obligation that was written
   but never checked is not evidence of anything. *)
let all_verified (r : report) =
  List.for_all
    (fun (rule : written_rule) ->
      Option.is_none rule.unproved_reason
      && List.for_all
           (fun (o : written_obligation) ->
             match o.check with Verified -> true | Not_checked | Failed _ -> false)
           rule.obligations)
    r.rules

let write_bundle ~out_dir ?check_with (bundle : Lint.Certify.bundle) =
  try
    mkdir_p out_dir;
    let rules =
      List.map
        (fun (rc : Lint.Certify.rule_certificate) ->
          match rc.status with
          | Lint.Certify.Unproved reason ->
              {
                rule_id = rc.rule_id;
                method_name = None;
                lemmas = [];
                obligations = [];
                unproved_reason = Some reason;
              }
          | Lint.Certify.Proved { how; lemmas; obligations } ->
              let sub = sanitize_dir rc.rule_id in
              let rule_dir = Filename.concat out_dir sub in
              mkdir_p rule_dir;
              let written_obs =
                List.map
                  (fun (ob : Smt.Smtlib_export.obligation) ->
                    let filename = ob.name ^ ".smt2" in
                    let rel_path = Filename.concat sub filename in
                    let full_path = Filename.concat out_dir rel_path in
                    Out_channel.with_open_bin full_path (fun oc ->
                        Out_channel.output_string oc ob.smt2);
                    let sha256 = "sha256:" ^ Ears.Spec_hash.sha256_hex ob.smt2 in
                    let check =
                      match check_with with
                      | None -> Not_checked
                      | Some solver -> (
                          match Smt.Smtlib_export.check_with_solver ~solver ob.smt2 with
                          | Ok () -> Verified
                          | Error msg -> Failed msg)
                    in
                    { name = ob.name; rel_path; sha256; check })
                  obligations
              in
              let method_name =
                match how with
                | Ears.Finding.Inductive -> Some "inductive"
                | Ears.Finding.Strengthened -> Some "strengthened"
                | Ears.Finding.Spacer -> Some "spacer"
              in
              {
                rule_id = rc.rule_id;
                method_name;
                lemmas;
                obligations = written_obs;
                unproved_reason = None;
              })
        bundle.rules
    in
    let report =
      { domain = bundle.domain; spec_hash = bundle.spec_hash; out_dir; checker = check_with; rules }
    in
    let manifest_path = Filename.concat out_dir "certificate.json" in
    Out_channel.with_open_bin manifest_path (fun oc ->
        Out_channel.output_string oc (Yojson.Safe.pretty_to_string (to_json report) ^ "\n"));
    Ok report
  with
  | Sys_error msg -> Error msg
  | Unix.Unix_error (err, _, arg) -> Error (Printf.sprintf "%s: %s" arg (Unix.error_message err))

let to_text (r : report) =
  let buf = Buffer.create 512 in
  let add fmt = Printf.bprintf buf fmt in
  let total_obs =
    List.fold_left (fun acc (rule : written_rule) -> acc + List.length rule.obligations) 0 r.rules
  in
  let proved_count =
    List.length
      (List.filter (fun (rule : written_rule) -> Option.is_none rule.unproved_reason) r.rules)
  in
  add "Certificate bundle: %s (%s)\n" r.domain r.spec_hash;
  add "Output: %s (%d/%d safety rules proved, %d SMT-LIB2 obligations)\n" r.out_dir proved_count
    (List.length r.rules) total_obs;
  (match r.checker with
  | None -> add "External checker: none (obligations not checked)\n"
  | Some c -> add "External checker: %s\n" c);
  List.iter
    (fun (rule : written_rule) ->
      match rule.unproved_reason with
      | Some reason -> add "  %s: UNPROVED (%s)\n" rule.rule_id reason
      | None ->
          let method_str = Option.value rule.method_name ~default:"proved" in
          let failed =
            List.filter_map
              (fun (o : written_obligation) ->
                match o.check with
                | Failed msg -> Some (o.name ^ ": " ^ msg)
                | Not_checked | Verified -> None)
              rule.obligations
          in
          let check_summary =
            match (r.checker, failed) with
            | None, _ -> " [unchecked]"
            | Some _, [] -> " [verified]"
            | Some _, errs -> " [FAILED: " ^ String.concat "; " errs ^ "]"
          in
          add "  %s: proved (%s, %d obligations)%s\n" rule.rule_id method_str
            (List.length rule.obligations) check_summary)
    r.rules;
  Buffer.contents buf
