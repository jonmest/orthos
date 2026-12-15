let string_of_source = function
  | Ears.Migration_plan.Carried -> "carried"
  | Computed e -> Ears.Ast.string_of_expr e
  | Host p -> "host ensures " ^ Ears.Ast.string_of_expr p
  | Empty -> "empty"
  | Unset -> "unset"

let clause_text (c : Ears.Migration_plan.clause) =
  Printf.sprintf "%s%s -> %s" c.source
    (match c.guard with Some g -> " where " ^ Ears.Ast.string_of_expr g | None -> "")
    c.target

(* A check's evidence as JSON: what it is about, and the level in lint's
   vocabulary *)
let migration_evidence_json (e : Migrate.evidence) =
  let str s = `String s in
  let about =
    match e.subject with
    | Totality state ->
        [ ("check", str "totality"); ("state", str state); ("clause", `Null); ("rule", `Null) ]
    | Preservation { state; clause; rule } ->
        [
          ("check", str "preservation");
          ("state", str state);
          ("clause", str clause);
          ("rule", str rule);
        ]
    | Continuation subject ->
        [
          ("check", str "continuation");
          ("state", `Null);
          ("clause", `Null);
          Ears.Report.subject_json subject;
        ]
  in
  `Assoc (about @ Ears.Report.level_json e.level)

let migration_evidence_text (e : Migrate.evidence) =
  match e.subject with
  | Totality state -> Printf.sprintf "%s is mapped" state
  | Preservation { clause; rule; _ } -> Printf.sprintf "%s keeps %s" clause rule
  | Continuation subject ->
      Printf.sprintf "migrated entities keep %s" (Ears.Finding.subject_name subject)

let continued_from_text : Migrate.Continuation.origin -> string = function
  | Old_invariants -> "invariants"
  | Old_certificate -> "certificate"

let migration_json (plan : Ears.Migration_plan.t) ~from_file ~to_file
    (checked : Migrate.result option) =
  let str s = `String s and opt f = function Some x -> f x | None -> `Null in
  `Assoc
    ([
       ("name", str plan.name);
       ("from", `Assoc [ ("file", str from_file); ("version", `Int plan.old_spec.version) ]);
       ("to", `Assoc [ ("file", str to_file); ("version", `Int plan.new_spec.version) ]);
       ( "clauses",
         `List
           (List.map
              (fun (c : Ears.Migration_plan.clause) ->
                `Assoc
                  [
                    ("id", str c.id);
                    ("implicit", `Bool c.implicit);
                    ("from", str c.source);
                    ("where", opt (fun g -> str (Ears.Ast.string_of_expr g)) c.guard);
                    ("to", str c.target);
                    ( "fields",
                      `Assoc
                        (List.map (fun (f, source) -> (f, str (string_of_source source))) c.fields)
                    );
                  ])
              plan.clauses) );
       ("dropped", `List (List.map str plan.dropped));
       ( "config_changes",
         `List
           (List.map
              (fun (c : Ears.Migration_plan.config_change) ->
                `Assoc
                  [
                    ("id", str c.change_id);
                    ("config", str c.config);
                    ("from", str (Ears.Ast.string_of_expr c.before));
                    ("to", str (Ears.Ast.string_of_expr c.after));
                  ])
              plan.config_changes) );
     ]
    @
    match checked with
    | None -> [ ("evidence", `Null); ("continued_from", `Null) ]
    | Some checked ->
        [
          ("evidence", `List (List.map migration_evidence_json checked.evidence));
          ("continued_from", str (continued_from_text checked.continued_from));
        ])
