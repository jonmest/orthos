open Cli_util
open Report
open Load
open Lint_run
open Migrate_run
module Lock = Reports.Lock

(* The lock file's content at a git revision *)
let lock_at_revision ~rev lock_file =
  if String.starts_with ~prefix:"-" rev then Error (Printf.sprintf "%S is not a git revision" rev)
  else
    let args =
      [|
        "git"; "-C"; Filename.dirname lock_file; "show"; rev ^ ":./" ^ Filename.basename lock_file;
      |]
    in
    let out, into, err = Unix.open_process_args_full "git" args (Unix.environment ()) in
    close_out into;
    let content = In_channel.input_all out in
    let message = String.trim (In_channel.input_all err) in
    match Unix.close_process_full (out, into, err) with
    | Unix.WEXITED 0 -> Ok content
    | Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _ ->
        Error (Printf.sprintf "cannot read it at %s: %s" rev message)

(* A lock file that cannot be used ends the run with status 2 *)
let lock_error r lock_file message =
  let message = Printf.sprintf "lock file %s: %s" lock_file message in
  emit r
    (located lock_file [ Ears.Finding.make Error LockFileError [] message ])
    ~text:(fun () -> Printf.eprintf "ERROR: %s\n" message);
  abort r 2

let read_lock_file r lock_file =
  match read_file lock_file with
  | content -> content
  | exception Sys_error _ ->
      lock_error r lock_file "cannot be read; lock rules with `orthos lock <spec> RULE-ID...`"

(* A lock that applies to [spec_file], with the spec it snapshots and that
   spec's imports. The snapshot has to type-check. *)
let load_lock r ~spec_file ~lock_file content =
  match Lock.of_string content with
  | Error message -> lock_error r lock_file message
  | Ok (lock, snapshot) ->
      if Lock.spec lock <> Filename.basename spec_file then
        lock_error r lock_file
          (Printf.sprintf "it locks rules of %s, not %s" (Lock.spec lock)
             (Filename.basename spec_file));
      let snapshot = link_definitions r spec_file snapshot in
      let imports = imported_specs r spec_file snapshot in
      (match Ears.Finding.errors (Ears.Typecheck.check ~imported_specs:imports snapshot) with
      | [] -> ()
      | f :: _ -> lock_error r lock_file ("its snapshot of the spec has errors: " ^ f.message));
      (lock, snapshot, imports)

(* The findings of the current spec against a lock: errors for each locked
   rule removed, weakened or changed, notes for those strengthened *)
let check_lock ~depth proof (lock, snapshot, old_imports) spec new_imports =
  Lock.check ~old_imports ~new_imports ~depth ~proof_timeout_ms:proof.per_rule_ms
    ~proof_budget_ms:proof.budget_ms (lock, snapshot) spec

let is_violation (f : Ears.Finding.finding) =
  f.kind = LockedRuleViolation
  || f.severity = Error
     && List.mem f.kind
          [
            MigrationInvariantViolation;
            MigrationReachesViolation;
            MigrationUnmappedState;
            MigrationResurrectsTerminal;
            MigrationReplyMismatch;
            MigrationUnhandledReply;
            MigrationEventMismatch;
          ]

(* 1 for a violated lock, 2 when a check could not be completed *)
let lock_status findings =
  if List.exists is_violation findings then 1 else if Ears.Finding.has_errors findings then 2 else 0

let report_lock_findings r ~spec_file findings =
  emit r (located spec_file findings) ~text:(fun () ->
      List.iter (print_finding ~file:spec_file) findings)

(* --- Systems --- *)

module System_lock = Reports.System_lock

(* The system as it is now; one that does not load ends the run *)
let load_system_lock r ~file ~lock_file content =
  match System_lock.of_string content with
  | Error message -> lock_error r lock_file message
  | Ok lock ->
      if System_lock.system lock <> Filename.basename file then
        lock_error r lock_file
          (Printf.sprintf "it locks %s, not %s" (System_lock.system lock) (Filename.basename file));
      lock

let check_system_lock r ~lock_file proof ~depth lock current =
  match
    System_lock.check ~depth ~timeout_ms:proof.per_rule_ms ~budget_ms:proof.budget_ms lock current
  with
  | Ok findings -> findings
  | Error message -> lock_error r lock_file message

let check_locks_system r ~depth proof ~lock_file content file =
  let lock = load_system_lock r ~file ~lock_file content in
  let current = load_system r file in
  let findings = check_system_lock r ~lock_file proof ~depth lock current in
  report_lock_findings r ~spec_file:file findings;
  let code = lock_status findings in
  (match code with
  | 0 ->
      say r "OK: %s locked (%s) intact"
        (plural (List.length (System_lock.locked lock)) "rule")
        (String.concat ", " (System_lock.locked lock))
  | 1 ->
      say r "LOCKED RULES VIOLATED: %s; a locked rule changes only by a human's decision"
        (String.concat ", "
           (List.concat_map
              (fun (f : Ears.Finding.finding) -> if is_violation f then f.rule_ids else [])
              findings))
  | _ -> say r "ERROR: the locked rules could not be fully checked");
  finish r code

let lock_system r ~depth proof ids all_safety accept ~lock_file file =
  let fail fmt =
    Printf.ksprintf
      (fun message ->
        say r "ERROR: %s" message;
        finish r 2)
      fmt
  in
  let current = load_system r file in
  let existing =
    if Sys.file_exists lock_file then
      Some (load_system_lock r ~file ~lock_file (read_lock_file r lock_file))
    else None
  in
  let requested = ids @ if all_safety then System_lock.invariant_ids current.system else [] in
  if requested = [] && existing = None then
    fail "name the rules to lock (orthos lock %s ID...), or pass --all-safety" file
  else
    let violated =
      match existing with
      | None -> []
      | Some lock -> check_system_lock r ~lock_file proof ~depth lock current
    in
    if List.exists is_violation violated && not accept then (
      report_lock_findings r ~spec_file:file violated;
      say r
        "ERROR: locked rules are violated; restore them, or pass --accept-changes if a human \
         reviewed the change, then the lock takes the system as it is now";
      finish r 1)
    else
      let previous = match existing with Some lock -> System_lock.locked lock | None -> [] in
      let kept = List.filter (fun id -> List.mem id (System_lock.ids current.system)) previous in
      let wanted = List.sort_uniq String.compare (kept @ requested) in
      match System_lock.create ~system_file:file current wanted with
      | Error message -> fail "%s" message
      | Ok lock -> (
          match write_file lock_file (System_lock.to_string lock) with
          | exception Sys_error message -> fail "cannot write the lock file: %s" message
          | () ->
              say r "OK: %s locked in %s: %s"
                (plural (List.length (System_lock.locked lock)) "rule")
                lock_file
                (String.concat ", " (System_lock.locked lock));
              finish r 0)

(* --- Specs and systems --- *)

let run_check_locks format depth proof lock_opt base_opt migration_opt spec_file =
  let r = start_report ~load_error:2 format "lock" spec_file in
  if is_system_file spec_file && Option.is_some migration_opt then (
    say r "ERROR: --migration applies to a spec; check the member spec's lock for it";
    finish r 2)
  else
    let lock_file = Option.value lock_opt ~default:(Lock.default_path spec_file) in
    let content =
      match base_opt with
      | None -> read_lock_file r lock_file
      | Some rev -> (
          match lock_at_revision ~rev lock_file with
          | Ok content -> content
          | Error message -> lock_error r lock_file message)
    in
    if is_system_file spec_file then check_locks_system r ~depth proof ~lock_file content spec_file
    else
      let lock = load_lock r ~spec_file ~lock_file content in
      (match base_opt with
      | Some rev when Sys.file_exists lock_file && read_file lock_file <> content ->
          say r "Note: %s differs from its version at %s; the lock at %s is the one checked"
            lock_file rev rev
      | Some _ | None -> ());
      let spec, new_imports = load_checked_spec_and_imports r spec_file in
      let lock', _, _ = lock in
      let findings = check_lock ~depth proof lock spec new_imports in
      let findings =
        match migration_opt with
        | None -> findings
        | Some mig_file -> (
            let lm = load_migration r mig_file in
            match check_loaded_migration ~depth proof lm with
            | _, _, Some checked ->
                Lock.cross_reference_migration ~locked:(Lock.locked lock') ~migration:checked
                  findings
            | _, _, None -> findings)
      in
      report_lock_findings r ~spec_file findings;
      let code = lock_status findings in
      let ids = String.concat ", " (Lock.locked lock') in
      (match code with
      | 0 -> say r "OK: %s locked (%s) intact" (plural (List.length (Lock.locked lock')) "rule") ids
      | 1 ->
          say r "LOCKED RULES VIOLATED: %s; a locked rule changes only by a human's decision"
            (String.concat ", "
               (List.concat_map
                  (fun (f : Ears.Finding.finding) -> if is_violation f then f.rule_ids else [])
                  findings))
      | _ -> say r "ERROR: the locked rules could not be fully checked");
      finish r code

let run_lock depth proof ids all_safety accept lock_opt spec_file =
  let r = start_report ~load_error:2 Text "lock" spec_file in
  let lock_file = Option.value lock_opt ~default:(Lock.default_path spec_file) in
  if is_system_file spec_file then
    lock_system r ~depth proof ids all_safety accept ~lock_file spec_file
  else
    let spec, imports = load_checked_spec_and_imports r spec_file in
    let existing =
      if Sys.file_exists lock_file then
        Some (load_lock r ~spec_file ~lock_file (read_lock_file r lock_file))
      else None
    in
    let requested = ids @ if all_safety then Lock.safety_ids spec else [] in
    let fail fmt =
      Printf.ksprintf
        (fun message ->
          say r "ERROR: %s" message;
          finish r 2)
        fmt
    in
    if requested = [] && existing = None then
      fail "name the rules to lock (orthos lock %s RULE-ID...), or pass --all-safety" spec_file
    else
      (* a lock is re-written only over locked rules that are intact, or when a
       human accepts their changes: it is the human's decision, and would
       otherwise make the baseline whatever the spec says now *)
      let violated =
        match existing with None -> [] | Some lock -> check_lock ~depth proof lock spec imports
      in
      if List.exists is_violation violated && not accept then (
        report_lock_findings r ~spec_file violated;
        say r
          "ERROR: locked rules are violated; restore them, or pass --accept-changes if a human \
           reviewed the change, then the lock takes the spec as it is now";
        finish r 1)
      else if Ears.Finding.has_errors violated && not (List.exists is_violation violated) then (
        report_lock_findings r ~spec_file violated;
        finish r 2)
      else
        let previous = match existing with Some (lock, _, _) -> Lock.locked lock | None -> [] in
        let kept =
          List.filter
            (fun id -> List.exists (fun (x : Ears.Ast.rule) -> x.id = id) spec.rules)
            previous
        in
        let dropped = List.filter (fun id -> not (List.mem id kept)) previous in
        let wanted = List.sort_uniq String.compare (kept @ requested) in
        match Lock.create ~spec_file ~source:(read_file spec_file) spec wanted with
        | Error message -> fail "%s" message
        | Ok lock -> (
            match write_file lock_file (Lock.to_string lock) with
            | exception Sys_error message -> fail "cannot write the lock file: %s" message
            | () ->
                if dropped <> [] then
                  say r "Note: %s no longer in %s, so no longer locked" (String.concat ", " dropped)
                    spec_file;
                say r "OK: %s locked in %s: %s"
                  (plural (List.length wanted) "rule")
                  lock_file
                  (String.concat ", " (Lock.locked lock));
                finish r 0)
