(* A runner that is killed takes everything with it. This runs the runner of these very tests, and kills it. *)
open Hunt.System

let gone pid = not (System_test.group_lives pid)

let%system "killed, with nothing left behind" = fun sb ->
  let tmp = dir sb in
  let runner = spawn sb ~cwd:(Sys.getcwd ()) ~env:[ ("TMPDIR", tmp); ("HUNT_LEFT", "1") ] [ Sys.executable_name; "--grep"; "one that is killed"; "--verbose" ] in
  wait_until (fun () -> exists sb "pid");
  let pid = int_of_string (String.trim (read sb "pid")) in
  check "it runs" (not (gone pid));
  signal runner Sys.sigkill;
  try wait_until (fun () -> gone pid && List.for_all (fun f -> not (String.starts_with ~prefix:"hunt-" f)) (Array.to_list (Sys.readdir tmp)))
  with e -> (try Unix.kill (-pid) Sys.sigkill with Unix.Unix_error _ -> ()); raise e

let () =
  if Sys.getenv_opt "HUNT_LEFT" <> None then
    test "one that is killed" (fun sb ->
        let out = Filename.concat (Sys.getenv "TMPDIR") "pid" in
        let starts = "i=0; while [ $i != 50 ]; do sleep 3600 & i=$((i+1)); done; wait" in
        ignore (spawn sb [ "sh"; "-c"; Printf.sprintf "echo $$ > %s.new; mv %s.new %s; %s" out out out starts ]);
        wait_until ~timeout:3600. (fun () -> false))
