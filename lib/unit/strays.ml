(* A runner of many libraries names them in its dune file, and one that is not named there is tested by nobody: green, and
   untrue. So the run says which libraries of the workspace have tests that neither it nor a runner of their own runs. *)

(* inline ones only: those against a running program often have a runner of their own *)
let tests = [ "let%test"; "let%golden"; "let%prop" ]
let skipped name = name = "" || name.[0] = '.' || name.[0] = '_' || name = "node_modules"
let entries dir = match Sys.readdir dir with names -> List.sort compare (Array.to_list names) | exception Sys_error _ -> []

let has_tests path =
  match Build.read path with
  | s -> Text.contains s "let%" && List.exists (fun line -> let line = String.trim line in List.exists (fun t -> String.starts_with ~prefix:t line) tests) (String.split_on_char '\n' s)
  | exception Sys_error _ -> false

(* its folder, and those below it that have no dune file of their own *)
let rec library_has_tests dir =
  List.exists
    (fun name ->
      let path = dir ^ "/" ^ name in
      if Filename.check_suffix name ".ml" || Filename.check_suffix name ".mlx" then has_tests path
      else (not (skipped name || String.contains name '.')) && Sys.is_directory path && (not (Sys.file_exists (path ^ "/dune"))) && library_has_tests path)
    (entries dir)

let find ~files =
  match Build.workspace () with
  | None -> []
  | Some workspace ->
    let ran = Hashtbl.create 64 in
    List.iter (fun f -> Hashtbl.replace ran (Build.library_of ~workspace f).folder ()) files;
    let rec walk dir found =
      let path = if dir = "" then workspace else workspace ^ "/" ^ dir in
      let names = entries path in
      let stray =
        (not (Hashtbl.mem ran dir)) && List.mem "dune" names
        &&
        match Build.read (path ^ "/dune") with
        | dune ->
          Text.contains dune "(library" && Text.contains dune "(preprocess" && (not (Text.contains dune "(inline_tests")) && library_has_tests path
        | exception Sys_error _ -> false
      in
      List.fold_left
        (fun found name ->
          if skipped name || String.contains name '.' then found
          else
            let below = if dir = "" then name else dir ^ "/" ^ name in
            if Sys.is_directory (workspace ^ "/" ^ below) then walk below found else found)
        (if stray then dir :: found else found)
        names
    in
    List.rev (walk "" [])
