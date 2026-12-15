type format = Text | Json

(* The formats of the documents [review] and [diff] write *)
type document_format = Markdown | Document_json

(* One command run's report. In text mode findings and status lines go to
   stderr as they occur; in JSON mode findings are collected and printed as
   one document on stdout when the run ends, and nothing else is printed. *)
type report = {
  format : format;
  command : string;
  file : string;
  trace : string option;
  mutable found : Ears.Report.located list;  (** newest first *)
  mutable evidence : Ears.Finding.evidence list option;  (** lint's, once known *)
  mutable assumes : (string * string list) list;
      (** lint's: the contracts each safety rule's evidence assumes *)
  load_error : int;  (** the exit status when a spec cannot be loaded *)
}

let start_report ?trace ?(load_error = 1) format command file =
  { format; command; file; trace; found = []; evidence = None; assumes = []; load_error }

(* Report findings; [text] prints them in text mode *)
let emit r located ~text =
  r.found <- List.rev_append located r.found;
  match r.format with Text -> text () | Json -> ()

(* A status line, printed only in text mode *)
let say r fmt =
  Printf.ksprintf (fun line -> match r.format with Text -> prerr_endline line | Json -> ()) fmt

let finish r code =
  (match r.format with
  | Text -> ()
  | Json ->
      Ears.Report.to_json ~command:r.command ~file:r.file ?trace:r.trace ?evidence:r.evidence
        ~assumes:r.assumes ~ok:(code = 0) (List.rev r.found)
      |> Yojson.Safe.pretty_to_string |> print_endline);
  code

(* End a run that cannot go on *)
let abort r code = exit (finish r code)
let located file findings = List.map (fun finding -> { Ears.Report.file; finding }) findings

let print_finding ?(indent = "") ~file f =
  String.split_on_char '\n' (Ears.Finding.format_finding ~file f)
  |> List.iter (fun line -> Printf.eprintf "%s%s\n" indent line)
