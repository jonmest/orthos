type entry = { key : string; text : string; answer : bool }
type t = { spec : string; marked : string list; entries : entry list }

let version = 1
let default_path spec_file = Filename.remove_extension spec_file ^ ".questions.json"
let empty ~spec = { spec; marked = []; entries = [] }
let recorded t = List.map (fun e -> (e.key, e.answer)) t.entries

let record t (q : Lint.Questions.question) =
  let entry = { key = q.key; text = q.text; answer = Lint.Questions.says_yes q.answer } in
  let others = List.filter (fun e -> e.key <> q.key) t.entries in
  { t with entries = List.sort (fun a b -> compare a.key b.key) (entry :: others) }

let yes_no b = if b then "yes" else "no"

let to_string t =
  Yojson.Safe.pretty_to_string
    (`Assoc
       [
         ("version", `Int version);
         ("spec", `String t.spec);
         ("marked", Json_util.string_list t.marked);
         ( "answers",
           `List
             (List.map
                (fun e ->
                  `Assoc
                    [
                      ("question", `String e.key);
                      ("text", `String e.text);
                      ("answer", `String (yes_no e.answer));
                    ])
                t.entries) );
       ])
  ^ "\n"

let of_string content =
  let open Yojson.Safe.Util in
  match Yojson.Safe.from_string content with
  | exception Yojson.Json_error msg -> Error ("not valid JSON: " ^ msg)
  | json -> (
      try
        match member "version" json with
        | `Int v when v = version ->
            let strings key =
              match member key json with `Null -> [] | l -> List.map to_string (to_list l)
            in
            let entry e =
              let key = to_string (member "question" e) in
              match to_string (member "answer" e) with
              | ("yes" | "no") as a ->
                  Ok
                    {
                      key;
                      text = (match member "text" e with `String s -> s | _ -> "");
                      answer = a = "yes";
                    }
              | other -> Error (Printf.sprintf "the answer to %s is %S, not yes or no" key other)
            in
            let entries =
              List.fold_left
                (fun acc e ->
                  Result.bind acc (fun es -> Result.map (fun x -> es @ [ x ]) (entry e)))
                (Ok [])
                (match member "answers" json with `Null -> [] | l -> to_list l)
            in
            Result.map
              (fun entries ->
                { spec = to_string (member "spec" json); marked = strings "marked"; entries })
              entries
        | _ -> Error (Printf.sprintf "not a version %d answers file" version)
      with Type_error (msg, _) -> Error ("malformed answers file: " ^ msg))
