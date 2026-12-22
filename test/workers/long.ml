(* sixteen files with 40 ms of work each, two tests a file; the second counts on the first *)
let work ms = let until = Sys.time () +. (ms /. 1000.) in while Sys.time () < until do () done

let () =
  for i = 1 to 16 do
    let case name = { Hunt_unit.library = ""; name = Printf.sprintf "%s %d" name i; file = Printf.sprintf "file%d.ml" i; line = 1; budget = 0. } in
    let seen = ref false in
    Hunt_unit.Ppx.test_unit (case "first") (fun () -> work 40.; seen := true; if i = 11 then Hunt_unit.fail "eleven");
    Hunt_unit.Ppx.test_unit (case "second") (fun () ->
        if Sys.getenv_opt "HUNT_DIE" <> None && i = 9 then Unix.kill (Unix.getpid ()) Sys.sigkill;
        Hunt_unit.check "the first ran here" !seen)
  done;
  exit (Hunt_unit.run ())
