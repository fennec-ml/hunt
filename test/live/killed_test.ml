(* A runner that is killed takes everything with it. This runs the runner of these very tests, and kills it. *)
open Hunt.System

let gone pid = match Unix.kill (int_of_string pid) 0 with () -> false | exception Unix.Unix_error _ -> true

let%system "killed, with nothing left behind" = fun sb ->
  let tmp = dir sb in
  let runner = spawn sb ~cwd:(Sys.getcwd ()) ~env:[ ("TMPDIR", tmp); ("HUNT_LEFT", "1") ] [ Sys.executable_name; "--grep"; "one that is killed"; "--verbose" ] in
  wait_until (fun () -> exists sb "pid");
  let pid = String.trim (read sb "pid") in
  check "it runs" (not (gone pid));
  signal runner Sys.sigkill;
  wait_until (fun () -> gone pid && List.for_all (fun f -> not (String.starts_with ~prefix:"hunt-" f)) (Array.to_list (Sys.readdir tmp)))

let () =
  if Sys.getenv_opt "HUNT_LEFT" <> None then
    test "one that is killed" (fun sb ->
        let out = Filename.concat (Sys.getenv "TMPDIR") "pid" in
        ignore (spawn sb [ "sh"; "-c"; Printf.sprintf "echo $$ > %s.new; mv %s.new %s; sleep 60 & wait" out out out ]);
        wait_until ~timeout:30. (fun () -> false))
