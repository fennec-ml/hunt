(* A test's folder cannot always go with the test: a program in a session of its own outlives it, and may still be writing there. Here it
   is a folder that nobody may write to. This runs the runner of these very tests, to hear what it says then. *)
open Hunt.System

let ( / ) = Filename.concat

let () =
  if Sys.getenv_opt "HUNT_OUTLIVED" <> None then
    test "one that is outlived" (fun sb ->
        write sb "locked/file" "";
        Unix.chmod (dir sb / "locked") 0o500)

let%system "a verdict is told, though the folder cannot be removed yet" = fun sb ->
  let env = [ ("TMPDIR", dir sb); ("HUNT_OUTLIVED", "1") ] in
  let said = succeed sb ~cwd:(Sys.getcwd ()) ~env [ Sys.executable_name; "--grep"; "one that is outlived"; "--verbose" ] in
  check "it is told" (contains said "ok  one that is outlived");
  let left () = List.filter (String.starts_with ~prefix:"hunt-") (Array.to_list (Sys.readdir (dir sb))) in
  List.iter (fun folder -> try Unix.chmod (dir sb / folder / "locked") 0o700 with Unix.Unix_error (ENOENT, _, _) -> ()) (left ());
  wait_until (fun () -> left () = [])
