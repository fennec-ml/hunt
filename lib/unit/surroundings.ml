let rec remove path =
  match Sys.is_directory path with
  | true when not (Sys_stubs.is_link path) ->
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Sys.rmdir path
  | _ -> Sys.remove path
  | exception Sys_error _ -> if Sys_stubs.is_link path then Sys.remove path

let with_files files f =
  let dir = Filename.temp_dir "hunt-" "" in
  Fun.protect ~finally:(fun () -> remove dir) (fun () ->
      List.iter (fun (name, content) -> Build.write (Filename.concat dir name) content) files;
      f dir)

let printed f =
  let flush () = Format.print_flush (); flush stdout in
  let file = Filename.temp_file "hunt-" ".out" in
  Fun.protect ~finally:(fun () -> Sys.remove file) (fun () ->
      flush ();
      let before = Sys_stubs.divert_stdout file in
      Fun.protect ~finally:(fun () -> flush (); Sys_stubs.restore_stdout before) f;
      Build.read file)
