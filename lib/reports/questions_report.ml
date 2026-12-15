module Q = Lint.Questions
module G = Lint.Guarantees

type shown = {
  questions : (Q.question * string option) list;
  guarantees : (G.t * string) list;
  temporal : (Q.temporal_guarantee * string) list;
  all : bool;
}

let default_limit = 10
let take n xs = List.filteri (fun i _ -> i < n) xs

(* By default, a question is worth showing when its answer is "yes" (the
   spec allows something), or when it changed since it was recorded *)
let worth_showing (q : Q.question) =
  (not (Q.settled q)) && (Q.says_yes q.answer || Option.is_some q.recorded)

let shown ?(all = false) ?(limit = default_limit) spec (r : Q.result) =
  let questions = if all then r.questions else take limit (List.filter worth_showing r.questions) in
  let guarantees = if all then r.guarantees else take limit r.guarantees in
  let needing =
    List.length (List.filter (fun (q : Q.question) -> Option.is_some q.pattern) questions)
  in
  let temporal =
    let all_temporal = Q.temporal_guarantees r in
    if all then all_temporal else take limit all_temporal
  in
  let ids = Q.fresh_ids spec (needing + List.length guarantees + List.length temporal) in
  let rec number qs ids =
    match qs with
    | [] -> ([], ids)
    | (q : Q.question) :: rest -> (
        match (q.pattern, ids) with
        | Some _, id :: ids ->
            let rest, ids = number rest ids in
            ((q, Some id) :: rest, ids)
        | Some _, [] | None, _ ->
            let rest, ids = number rest ids in
            ((q, None) :: rest, ids))
  in
  let questions, ids = number questions ids in
  let n = List.length guarantees in
  let rest = List.filteri (fun i _ -> i >= n) ids in
  {
    questions;
    guarantees = List.combine guarantees (take n ids);
    temporal = List.combine temporal (take (List.length temporal) rest);
    all;
  }

let temporal_rule (g, id) = Q.temporal_rule ~id g
let plural n word = Printf.sprintf "%d %s%s" n word (if n = 1 then "" else "s")

let answer_text (q : Q.question) =
  match q.answer with
  | Yes _ -> "yes"
  | No_proved -> "no (proved for every reachable state)"
  | No_within 0 -> "no (not proved; no path was searched)"
  | No_within n -> Printf.sprintf "no (no path of up to %s; not proved)" (plural n "step")

let indent prefix text =
  String.concat "\n" (List.map (fun l -> prefix ^ l) (String.split_on_char '\n' text))

(* A path as a shell word: quoted only when it needs to be *)
let shell_word s =
  if
    s <> ""
    && String.for_all
         (function
           | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '/' | '.' | '_' | '-' -> true | _ -> false)
         s
  then s
  else Filename.quote s

let question_lines ~file (i, ((q : Q.question), id)) =
  let head =
    Printf.sprintf "%d. %s %s" (i + 1) q.text (String.uppercase_ascii (Q.string_of_answer q.answer))
  in
  let why = match q.why with [] -> [] | ws -> [ "   ranked up: " ^ String.concat "; " ws ] in
  let path =
    match q.answer with
    | Yes path -> [ indent " " (Ears.Finding.format_counterexample path) ]
    | No_proved | No_within _ -> []
  in
  let detail =
    match q.answer with No_proved | No_within _ -> [ "   " ^ answer_text q ] | Yes _ -> []
  in
  let remedy =
    match (q.answer, Option.bind id (fun id -> Q.suggested_rule ~id q), q.last_rule) with
    | Yes _, Some rule, _ -> [ "   if that is wrong, add:  " ^ rule ]
    | Yes _, None, Some last ->
        [
          Printf.sprintf
            "   if that is wrong, narrow %s (the path's last step): no rule over two consecutive \
             states can be stated"
            last;
        ]
    | Yes _, None, None | (No_proved | No_within _), _, _ -> []
  in
  let record =
    [
      Printf.sprintf "   if it is intended:  orthos harden --only questions %s --accept %s"
        (shell_word file) q.key;
    ]
  in
  let recorded =
    match q.recorded with
    | Some r -> [ Printf.sprintf "   recorded as %s" (if r then "yes" else "no") ]
    | None -> []
  in
  (head :: why) @ detail @ path @ remedy @ recorded @ record @ [ "" ]

let to_text ~file (spec : Ears.Ast.spec) (r : Q.result) shown =
  let total = List.length r.questions in
  let settled = List.length (List.filter Q.settled r.questions) in
  let yes = List.length (List.filter (fun (q : Q.question) -> Q.says_yes q.answer) r.questions) in
  let summary =
    Printf.sprintf
      "Questions about %s: %s (%d yes), %d shown; %d decided by the spec; %s recorded. Paths \
       searched to depth %d."
      spec.domain (plural total "question") yes (List.length shown.questions)
      (List.length r.decided) (plural settled "answer") r.depth
  in
  let more =
    if shown.all then []
    else
      [
        Printf.sprintf
          "Shown: the %s that the spec allows; --all shows every question, its answer and the \
           questions the spec decides."
          (if List.length shown.questions = 1 then "question"
           else plural (List.length shown.questions) "question");
      ]
  in
  let questions =
    List.concat_map (question_lines ~file) (List.mapi (fun i q -> (i, q)) shown.questions)
  in
  let decided =
    if not shown.all then []
    else
      "Decided by the spec (not asked):"
      :: List.map (fun (d : Q.decided) -> Printf.sprintf "- %s %s" d.d_text d.how) r.decided
      @ [ "" ]
  in
  let guarantees =
    match shown.guarantees with
    | [] -> [ "No unstated guarantees found." ]
    | gs ->
        Printf.sprintf
          "Unstated guarantees: true in every reachable state, stated by no rule (%d of %d shown):"
          (List.length gs) (List.length r.guarantees)
        :: List.map (fun (g, id) -> "  " ^ G.rule_text spec ~id g) gs
  in
  let temporal =
    match shown.temporal with
    | [] -> []
    | ts ->
        ""
        :: Printf.sprintf
             "Unstated temporal guarantees: true on every path, stated by no rule (%d of %d shown):"
             (List.length ts)
             (List.length (Q.temporal_guarantees r))
        :: List.map (fun t -> "  " ^ temporal_rule t) ts
  in
  String.concat "\n" ((summary :: more) @ [ "" ] @ questions @ decided @ guarantees @ temporal)
  ^ "\n"

let version = 1

let question_json ((q : Q.question), id) : Yojson.Safe.t =
  let opt key = function Some v -> [ (key, v) ] | None -> [] in
  `Assoc
    ([
       ("key", `String q.key);
       ("family", `String (Q.string_of_family q.family));
       ("question", `String q.text);
       ("answer", `String (Q.string_of_answer q.answer));
       ( "evidence",
         `String
           (match q.answer with
           | Yes _ -> "path"
           | No_proved -> "proved"
           | No_within _ -> "bounded") );
       ("rank", `Int q.score);
       ("why", Json_util.string_list q.why);
       ("settled", `Bool (Q.settled q));
     ]
    @ (match q.answer with No_within n -> [ ("depth", `Int n) ] | Yes _ | No_proved -> [])
    @ opt "counterexample"
        (match q.answer with
        | Yes path -> Some (Ears.Report.counterexample_json path)
        | No_proved | No_within _ -> None)
    @ opt "last_rule" (Option.map (fun r -> `String r) q.last_rule)
    @ opt "suggested_rule"
        (Option.map (fun r -> `String r) (Option.bind id (fun id -> Q.suggested_rule ~id q)))
    @ opt "recorded" (Option.map (fun r -> `String (if r then "yes" else "no")) q.recorded))

let to_json ~file (spec : Ears.Ast.spec) (r : Q.result) shown : Yojson.Safe.t =
  let count p = List.length (List.filter p r.questions) in
  `Assoc
    [
      ("version", `Int version);
      ("command", `String "questions");
      ("file", `String file);
      ("domain", `String spec.domain);
      ("depth", `Int r.depth);
      ( "summary",
        `Assoc
          [
            ("questions", `Int (List.length r.questions));
            ("yes", `Int (count (fun q -> Q.says_yes q.answer)));
            ("shown", `Int (List.length shown.questions));
            ("recorded", `Int (count Q.settled));
            ("decided", `Int (List.length r.decided));
            ("guarantees", `Int (List.length r.guarantees));
          ] );
      ("questions", `List (List.map question_json shown.questions));
      ( "decided",
        `List
          (List.map
             (fun (d : Q.decided) ->
               `Assoc
                 [
                   ("key", `String d.d_key);
                   ("question", `String d.d_text);
                   ("decided_by", Json_util.string_list d.by);
                   ("how", `String d.how);
                 ])
             r.decided) );
      ( "guarantees",
        `List
          (List.map
             (fun ((g : G.t), id) ->
               `Assoc
                 [
                   ("id", `String id);
                   ("rule", `String (G.rule_text spec ~id g));
                   ("state", match g.state with Some s -> `String s | None -> `Null);
                   ("predicate", `String (Ears.Ast.string_of_expr g.predicate));
                   ("family", `String (G.string_of_family g.family));
                 ])
             shown.guarantees) );
      ( "temporal_guarantees",
        `List
          (List.map
             (fun (((g : Q.temporal_guarantee), id) as t) ->
               `Assoc
                 [
                   ("id", `String id);
                   ("rule", `String (temporal_rule t));
                   ("answers", Json_util.string_list g.keys);
                 ])
             shown.temporal) );
    ]

(* --- Review section --- *)

let code s = "`" ^ s ^ "`"

let to_markdown ~file (spec : Ears.Ast.spec) (r : Q.result) shown =
  let question (i, ((q : Q.question), id)) =
    let answer =
      match q.answer with
      | Yes path -> Printf.sprintf "yes, e.g. %s" (code (Review.path_text path))
      | No_proved | No_within _ -> answer_text q
    in
    let why = match q.why with [] -> "" | ws -> Printf.sprintf " (%s)" (String.concat "; " ws) in
    let remedy =
      match (q.answer, Option.bind id (fun id -> Q.suggested_rule ~id q)) with
      | Yes _, Some rule -> [ "   - if that is wrong, add " ^ code rule ]
      | Yes _, None | (No_proved | No_within _), _ -> []
    in
    (Printf.sprintf "%d. **%s** %s%s" (i + 1) q.text answer why :: remedy)
    @ [
        Printf.sprintf "   - if it is intended: %s"
          (code
             (Printf.sprintf "orthos harden --only questions %s --accept %s" (shell_word file) q.key));
      ]
  in
  let settled = List.length (List.filter Q.settled r.questions) in
  let questions =
    match shown.questions with
    | [] ->
        [
          Printf.sprintf
            "No question has a surprising answer (%s, %d decided by the spec, %s recorded)."
            (plural (List.length r.questions) "question")
            (List.length r.decided) (plural settled "answer");
        ]
    | qs ->
        Printf.sprintf
          "Yes/no questions about what the spec allows, answered with a shortest path or a proof \
           (%s, %d decided by the spec, %s recorded; `orthos harden --only questions %s --all` \
           lists them all):"
          (plural (List.length r.questions) "question")
          (List.length r.decided) (plural settled "answer") (shell_word file)
        :: ""
        :: List.concat_map question (List.mapi (fun i q -> (i, q)) qs)
  in
  let guarantees =
    match shown.guarantees with
    | [] -> [ "None found." ]
    | gs ->
        "True in every reachable state, but stated by no rule: state the ones callers rely on."
        :: ""
        :: List.map (fun (g, id) -> "- " ^ code (G.rule_text spec ~id g)) gs
  in
  let temporal =
    match shown.temporal with
    | [] -> []
    | ts ->
        "" :: "True on every path, but stated by no rule:" :: ""
        :: List.map (fun t -> "- " ^ code (temporal_rule t)) ts
  in
  String.concat "\n"
    ([ "## Questions for the author"; "" ]
    @ questions
    @ [ ""; "## Unstated guarantees"; "" ]
    @ guarantees @ temporal)
  ^ "\n"
