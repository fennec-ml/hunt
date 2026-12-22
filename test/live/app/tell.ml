(* What time is it? With an argument, again at every line it reads. *)
let () =
  let tell () = Printf.printf "%.0f\n%!" (Unix.time ()) in
  tell ();
  if Array.length Sys.argv > 1 then try while true do ignore (read_line ()); tell () done with End_of_file -> ()
