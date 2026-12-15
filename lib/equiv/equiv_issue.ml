open Ears.Ast
module F = Ears.Finding

type side = Old | New | Map_file
type issue = { side : side; finding : F.finding }
type t = { issues : issue list; basis : string list; excluded : string list; skipped : bool }

let equivalent t = not (List.exists (fun i -> i.finding.severity = F.Error) t.issues)

let line_of (spec : spec) id =
  List.find_map (fun (r : rule) -> if r.id = id then Some r.line else None) spec.rules

let issue ?line ?witness ?state ?event ~side kind ids fmt =
  Printf.ksprintf
    (fun message ->
      { side; finding = F.make ?line ?witness ?state ?event F.Error kind ids message })
    fmt

let distinct xs = List.fold_left (fun acc x -> if List.mem x acc then acc else acc @ [ x ]) [] xs
