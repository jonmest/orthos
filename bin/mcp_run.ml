type run = Finished of { code : int; stdout : string; stderr : string } | Timed_out

let read_all path = In_channel.with_open_bin path In_channel.input_all

(* Run orthos with [args]. The child gets no stdin (it is the protocol's), and
   its output goes to files, so a chatty child cannot fill a pipe and hang. It
   is killed when it outlives [timeout] seconds. *)
let run_cli ~timeout args =
  let out_path = Filename.temp_file "orthos-mcp" ".out"
  and err_path = Filename.temp_file "orthos-mcp" ".err" in
  let open_out_fd path = Unix.openfile path [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
  let null = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
  let out_fd = open_out_fd out_path and err_fd = open_out_fd err_path in
  Fun.protect
    ~finally:(fun () ->
      List.iter Unix.close [ null; out_fd; err_fd ];
      List.iter (fun p -> try Sys.remove p with Sys_error _ -> ()) [ out_path; err_path ])
    (fun () ->
      let exe = Sys.executable_name in
      let pid = Unix.create_process exe (Array.of_list (exe :: args)) null out_fd err_fd in
      let deadline = Unix.gettimeofday () +. float_of_int timeout in
      let rec wait () =
        match Unix.waitpid [ Unix.WNOHANG ] pid with
        | 0, _ when Unix.gettimeofday () > deadline ->
            Unix.kill pid Sys.sigkill;
            ignore (Unix.waitpid [] pid);
            Timed_out
        | 0, _ ->
            Unix.sleepf 0.02;
            wait ()
        | _, (Unix.WEXITED code | Unix.WSIGNALED code | Unix.WSTOPPED code) ->
            Finished { code; stdout = read_all out_path; stderr = read_all err_path }
      in
      wait ())
