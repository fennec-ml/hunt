(* The time of a test is its own: whoever reads what a run says may take longer than any test has. Here nobody reads for a while, so the
   run stands still between two tests, and each has a tenth of a second. *)

let many = 2000 (* more than a pipe holds *)

let run_them () =
  for i = 1 to many do Hunt_unit.test (Printf.sprintf "%s %d" (String.make 60 '.') i) (fun () -> true) done;
  Hunt_unit.main ()

let () =
  if Sys.getenv_opt "HUNT_LIMIT_S" <> None then run_them ()
  else begin
    let from_them, theirs = Unix.pipe ~cloexec:true () in
    let env = Array.append [| "HUNT_LIMIT_S=0.1" |] (Unix.environment ()) in
    let pid = Unix.create_process_env Sys.executable_name [| Sys.executable_name; "--verbose" |] env Unix.stdin theirs Unix.stderr in
    Unix.close theirs;
    Unix.sleepf 0.4;
    let said = In_channel.input_all (Unix.in_channel_of_descr from_them) in
    let _, status = Unix.waitpid [] pid in
    if status <> WEXITED 0 || Hunt_unit.count_of said "ok" <> many then begin
      prerr_endline (String.sub said (max 0 (String.length said - 500)) (min 500 (String.length said)));
      exit 1
    end
  end
