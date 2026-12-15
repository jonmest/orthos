open Cli_util
open Report
open Load
open Lint_run

(* The answers recorded for a spec, or none yet *)
let load_answers r ~answers_file ~spec_file =
  if not (Sys.file_exists answers_file) then
    Reports.Answers.empty ~spec:(Filename.basename spec_file)
  else
    match Reports.Answers.of_string (read_file answers_file) with
    | Ok answers -> answers
    | Error message ->
        Printf.eprintf "ERROR: %s: %s\n" answers_file message;
        abort r 1

(* The questions about a spec, with the answers recorded next to it (or
   in [answers_file]) and the states marked there or with [after] *)
(* The states a production log shows, as guarantee candidates see them
   (FIND-03): the status, and the Int and Bool entity fields *)
let observations spec log_file =
  let entity = List.tl (Ears.Ast.entity_fields spec) in
  List.map
    (fun state ->
      let fields = List.filter (fun (name, _) -> List.mem_assoc name entity) state in
      {
        Lint.Observed.status = Traces.Event_decode.status_of_state state;
        ints =
          List.filter_map
            (fun (name, (v : Traces.Trace.value)) ->
              match v with
              | VInt n -> Some (name, n)
              | VBool _ | VString _ | VState _ | VEnum _ | VSet _ | VMap _ -> None)
            fields;
        bools =
          List.filter_map
            (fun (name, (v : Traces.Trace.value)) ->
              match v with
              | VBool b -> Some (name, b)
              | VInt _ | VString _ | VState _ | VEnum _ | VSet _ | VMap _ -> None)
            fields;
      })
    (Traces.Log_diff.visited ~source:log_file spec (read_file log_file))

let ask_questions r ~depth proof ~imported_specs ?(after = []) ?log ~answers_file ~spec_file spec =
  let answers = load_answers r ~answers_file ~spec_file in
  (match List.filter (fun s -> not (List.mem s spec.Ears.Ast.states)) (answers.marked @ after) with
  | [] -> ()
  | unknown ->
      Printf.eprintf "ERROR: %s names no state of %s: %s\n"
        (if List.exists (fun s -> List.mem s after) unknown then "--after" else answers_file)
        spec.domain (String.concat ", " unknown);
      abort r 1);
  let result =
    Lint.Questions.ask ~imported_specs ~depth ~proof_timeout_ms:proof.per_rule_ms
      ~budget_ms:proof.budget_ms ~marked:(answers.marked @ after)
      ~recorded:(Reports.Answers.recorded answers)
      ?observed:(Option.map (observations spec) log)
      spec
  in
  (answers, result)

let run_questions format depth proof all after accept answers_opt log spec_file =
  let r = start_report format "questions" spec_file in
  let spec, imported_specs = load_checked_spec_and_imports r spec_file in
  let answers_file = Option.value answers_opt ~default:(Reports.Answers.default_path spec_file) in
  let answers, result =
    ask_questions r ~depth proof ~imported_specs ~after ?log ~answers_file ~spec_file spec
  in
  let result =
    match accept with
    | [] -> result
    | keys -> (
        let find key =
          List.find_opt (fun (q : Lint.Questions.question) -> q.key = key) result.questions
        in
        match List.filter (fun k -> find k = None) keys with
        | _ :: _ as unknown ->
            Printf.eprintf
              "ERROR: no question with the key %s (run `orthos harden --only questions %s --all` \
               for every key)\n"
              (String.concat ", " unknown) spec_file;
            abort r 1
        | [] ->
            let recorded =
              List.fold_left
                (fun a k -> Reports.Answers.record a (Option.get (find k)))
                answers keys
            in
            write_file answers_file (Reports.Answers.to_string recorded);
            Printf.eprintf "OK: recorded %s in %s\n"
              (plural (List.length keys) "answer")
              answers_file;
            {
              result with
              questions =
                List.map
                  (fun (q : Lint.Questions.question) ->
                    if List.mem q.key keys then
                      { q with recorded = Some (Lint.Questions.says_yes q.answer) }
                    else q)
                  result.questions;
            })
  in
  let shown = Reports.Questions_report.shown ~all spec result in
  (match format with
  | Text -> print_string (Reports.Questions_report.to_text ~file:spec_file spec result shown)
  | Json ->
      print_endline
        (Yojson.Safe.pretty_to_string
           (Reports.Questions_report.to_json ~file:spec_file spec result shown)));
  0
