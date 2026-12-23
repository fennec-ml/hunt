(* A worker that is hired by hand, with a file in place of the queue. It works for whoever started it, and not for one who is gone. *)

let read file = In_channel.with_open_bin file In_channel.input_all

let results employer =
  let out = Unix.openfile "results" [ O_CREAT; O_TRUNC; O_WRONLY ] 0o600 in
  Unix.close out;
  let env = Array.append [| Printf.sprintf "HUNT_WORKER=%d results" employer |] (Unix.environment ()) in
  let pid = Unix.create_process_env "/bin/sh" [| "sh"; "-c"; "exec ./long.exe 3<queue" |] env Unix.stdin Unix.stdout Unix.stderr in
  assert (snd (Unix.waitpid [] pid) = WEXITED 0);
  if Sys.file_exists "results" then Some (String.length (read "results") > 0) else None

let () =
  Out_channel.with_open_bin "queue" (fun oc -> output_string oc "\000\000\000\000");
  assert (results (Unix.getpid ()) = Some true);
  assert (results 1 = None);
  Sys.remove "queue"
