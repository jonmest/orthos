open Cmdliner

let main_cmd =
  let doc = "Compile formal EARS requirements into verified, locked Sans-I/O cores." in
  let info = Cmd.info "orthos" ~version:"0.1.0" ~doc in
  Cmd.group info
    (Cli_check.cmds @ Cli_harden.cmds @ Cli_doc.cmds @ Cli_export.cmds @ Cli_build.cmds
   @ Cli_runtime.cmds @ Cli_agent.cmds)

(* A file the user named cannot be read or written (a missing directory,
   no permission): report it as an error, not as an internal one *)
let () =
  exit
    (try Cmd.eval' ~catch:false main_cmd
     with Sys_error message ->
       Printf.eprintf "ERROR: %s\n" message;
       2)
