open Ears
module S = System_ast
module F = Finding

type t = { system : string; locked : string list; files : (string * string) list }

let system t = t.system
let locked t = t.locked
let version = 1

(* --- The files a system reads --- *)

(* [a/./b/../c] as [a/c]; leading [..] stay *)
let normalize path =
  let parts = String.split_on_char '/' path in
  let rec go acc = function
    | [] -> List.rev acc
    | ("." | "") :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with
        | x :: acc' when x <> ".." -> go acc' rest
        | _ :: _ | [] -> go (".." :: acc) rest)
    | p :: rest -> go (p :: acc) rest
  in
  String.concat "/" (go [] parts)

let read file = In_channel.with_open_bin file In_channel.input_all

let imports_of_spec file =
  match Parse.source_of_file file with
  | Ok (Spec spec) ->
      List.map (fun (i : Ast.import_decl) -> i.import_path) (spec.imports @ spec.uses)
  | Ok (Definitions _) | Error _ -> []

(* Every file the system reads, by its path from the system's directory:
   the system file, its member specs and definitions files, and theirs *)
let files system_file (sys : S.t) =
  let dir = Filename.dirname system_file in
  let rec visit seen = function
    | [] -> seen
    | rel :: rest ->
        if List.mem_assoc rel seen then visit seen rest
        else
          let file = Filename.concat dir rel in
          let text = read file in
          let below =
            List.map
              (fun p -> normalize (Filename.concat (Filename.dirname rel) p))
              (imports_of_spec file)
          in
          visit (seen @ [ (rel, text) ]) (rest @ below)
  in
  (Filename.basename system_file, read system_file)
  :: visit [] (List.map (fun (i : Ast.import_decl) -> normalize i.import_path) sys.imports)

let ids (sys : S.t) =
  List.map (fun (r : S.rule) -> r.id) sys.rules
  @ List.map (fun (i : S.invariant) -> i.inv_id) sys.invariants

let invariant_ids (sys : S.t) = List.map (fun (i : S.invariant) -> i.inv_id) sys.invariants

let create ~system_file (loaded : System.Load.t) wanted =
  match List.filter (fun id -> not (List.mem id (ids loaded.system))) wanted with
  | [] ->
      let order = ids loaded.system in
      Ok
        {
          system = Filename.basename system_file;
          locked = List.filter (fun id -> List.mem id wanted) order;
          files = files system_file loaded.system;
        }
  | missing ->
      Error
        (Printf.sprintf "%s has no rule or invariant %s" (Filename.basename system_file)
           (String.concat ", " missing))

(* --- The lock file --- *)

let to_string t =
  let sys_text = List.assoc t.system t.files in
  let sys = Result.to_option (Parse.system_of_string sys_text) in
  let lines = System_text.lines sys_text in
  let text id =
    match sys with
    | None -> ""
    | Some sys -> (
        match List.find_opt (fun (r : S.rule) -> r.id = id) sys.rules with
        | Some r -> System_text.rule lines r
        | None -> (
            match List.find_opt (fun (i : S.invariant) -> i.inv_id = id) sys.invariants with
            | Some i -> System_text.invariant lines i
            | None -> ""))
  in
  Yojson.Safe.pretty_to_string
    (`Assoc
       [
         ("version", `Int version);
         ("system", `String t.system);
         ( "locked",
           `List
             (List.map
                (fun id -> `Assoc [ ("id", `String id); ("text", `String (text id)) ])
                t.locked) );
         ("files", `Assoc (List.map (fun (p, text) -> (p, `String text)) t.files));
       ])
  ^ "\n"

let of_string content =
  let open Yojson.Safe.Util in
  match Yojson.Safe.from_string content with
  | exception Yojson.Json_error e -> Error ("not JSON: " ^ e)
  | json -> (
      try
        match member "version" json with
        | `Int v when v = version ->
            let system = to_string (member "system" json) in
            let files =
              List.map (fun (p, text) -> (p, to_string text)) (to_assoc (member "files" json))
            in
            let locked =
              List.map (fun l -> to_string (member "id" l)) (to_list (member "locked" json))
            in
            if not (List.mem_assoc system files) then Error ("its snapshot lacks " ^ system)
            else Ok { system; locked; files }
        | _ -> Error "an unknown version of the system lock format"
      with Type_error (message, _) -> Error ("not a system lock: " ^ message))

(* --- Checking --- *)

(* The snapshot as files on disk, so that it loads as the system did: the
   system file deep enough that every [../] import stays inside *)
let materialize t =
  let ups =
    List.fold_left
      (fun acc (p, _) ->
        let rec count n = function ".." :: rest -> count (n + 1) rest | _ -> n in
        max acc (count 0 (String.split_on_char '/' p)))
      0 t.files
  in
  let root = Filename.temp_dir "orthos-lock" "" in
  let dir = List.fold_left (fun d _ -> Filename.concat d "d") root (List.init ups Fun.id) in
  let rec mkdir_p d =
    if not (Sys.file_exists d) then (
      mkdir_p (Filename.dirname d);
      Sys.mkdir d 0o700)
  in
  List.iter
    (fun (p, text) ->
      let file = Filename.concat dir p in
      mkdir_p (Filename.dirname file);
      Out_channel.with_open_bin file (fun oc -> output_string oc text))
    t.files;
  (root, Filename.concat dir t.system)

let rec remove path =
  if Sys.is_directory path then (
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Sys.rmdir path)
  else Sys.remove path

let violation ?line id fmt =
  Printf.ksprintf (fun message -> F.make ?line Error LockedRuleViolation [ id ] message) fmt

let check ~depth ~timeout_ms ~budget_ms t (current : System.Load.t) =
  let root, snapshot_file = materialize t in
  Fun.protect
    ~finally:(fun () -> remove root)
    (fun () ->
      match (System.Load.load snapshot_file).loaded with
      | None -> Error "its snapshot of the system does not load"
      | Some snapshot ->
          let locked_invariants =
            List.filter
              (fun (i : S.invariant) -> List.mem i.inv_id t.locked)
              snapshot.system.invariants
          in
          let rule_findings =
            List.filter_map
              (fun (r : S.rule) ->
                if not (List.mem r.id t.locked) then None
                else
                  match List.find_opt (fun (r' : S.rule) -> r'.id = r.id) current.system.rules with
                  | None -> Some (violation r.id "the locked rule %s was removed" r.id)
                  | Some r' when { r with line = 0 } <> { r' with line = 0 } ->
                      Some (violation ~line:r'.line r.id "the locked rule %s was changed" r.id)
                  | Some _ -> None)
              snapshot.system.rules
          in
          let removed =
            List.filter_map
              (fun (i : S.invariant) ->
                if List.mem i.inv_id (invariant_ids current.system) then None
                else Some (violation i.inv_id "the locked invariant %s was removed" i.inv_id))
              locked_invariants
          in
          let settled =
            System_diff.settle ~depth ~timeout_ms ~budget_ms
              ~old_system:
                { snapshot with system = { snapshot.system with invariants = locked_invariants } }
              current
          in
          let line_of id =
            List.find_map
              (fun (i : S.invariant) -> if i.inv_id = id then Some i.inv_line else None)
              current.system.invariants
          in
          let kept =
            List.filter_map
              (fun ((i : S.invariant), (k : System_diff.kept)) ->
                let violation fmt = violation ?line:(line_of i.inv_id) i.inv_id fmt in
                match k with
                | Holds _ -> None
                | Broken path ->
                    Some
                      {
                        (violation
                           "the locked invariant %s, as locked, no longer holds: the system \
                            reaches a state that breaks it"
                           i.inv_id)
                        with
                        counterexample = Some path;
                      }
                | Unstatable reason ->
                    Some
                      (violation "the locked invariant %s, as locked, can no longer be stated: %s"
                         i.inv_id reason)
                | Unchecked reason ->
                    Some
                      (F.make Error Unknown [ i.inv_id ]
                         (Printf.sprintf "the locked invariant %s is not checked: %s" i.inv_id
                            reason)))
              settled
          in
          Ok (rule_findings @ removed @ kept))
