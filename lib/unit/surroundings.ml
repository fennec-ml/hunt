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

let printed ?(errors = false) f =
  let flush () = Format.print_flush (); flush stdout; if errors then (Format.pp_print_flush Format.err_formatter (); flush stderr) in
  let file = Filename.temp_file "hunt-" ".out" in
  let diverted which f =
    let before = Sys_stubs.divert which file in
    Fun.protect ~finally:(fun () -> flush (); Sys_stubs.restore which before) f
  in
  Fun.protect ~finally:(fun () -> Sys.remove file) (fun () ->
      flush ();
      diverted 1 (if errors then fun () -> diverted 2 f else f);
      Build.read file)
let%test "what is printed, errors too" =
  let speak () = print_string "a"; prerr_string "b"; Printf.printf "c"; Format.eprintf "d" in
  printed ~errors:true speak |> String.length = 4 && printed (fun () -> print_string "a"; Format.printf "@[c@]") = "ac"

let with_env vars f =
  let set (name, value) = match value with Some v -> Sys_stubs.setenv name v | None -> Sys_stubs.unsetenv name in
  let before = List.map (fun (name, _) -> (name, Sys.getenv_opt name)) vars in
  Fun.protect ~finally:(fun () -> List.iter set (List.rev before)) (fun () ->
      List.iter (fun (name, value) -> set (name, if value = "" then None else Some value)) vars;
      f ())
let%test "tests run in UTC" = (Unix.localtime 0.).tm_hour = 0 && with_env [ ("TZ", "UTC-2") ] (fun () -> (Unix.localtime 0.).tm_hour) = 2 && (Unix.localtime 0.).tm_hour = 0
let%test "variables, and as they were" =
  let seen () = (Sys.getenv_opt "HUNT_A", Sys.getenv_opt "HOME" <> None) in
  let before = seen () in
  with_env [ ("HUNT_A", "1"); ("HOME", "") ] seen = (Some "1", false) && seen () = before && before = (None, true)

let files ?(ending = "") under =
  let rec look path = match Sys.is_directory path with
    | true -> Sys.readdir path |> Array.to_list |> List.sort compare |> List.filter (fun f -> f.[0] <> '.' && f <> "_build" && f <> "node_modules") |> List.concat_map (fun f -> look (Filename.concat path f))
    | false -> if String.ends_with ~suffix:ending path then [ path ] else []
    | exception Sys_error _ -> []
  in
  match look under with
  | [] -> Check.fail (Printf.sprintf "no file %sunder %s (in %s): is it in the (deps) of these tests, as (source_tree %s)?" (if ending = "" then "" else "ending in " ^ ending ^ " ") under (Sys.getcwd ()) under)
  | l -> l

let lines_with text files =
  List.concat_map
    (fun file ->
      String.split_on_char '\n' (Build.read file)
      |> List.mapi (fun i l -> if Text.contains l text then Some (Printf.sprintf "%s:%d: %s" file (i + 1) (String.trim l)) else None)
      |> List.filter_map Fun.id)
    files
let%test "a rule about the source" =
  with_files [ ("a/one.ml", "let x = 1\nlet y = failwith \"no\"\n"); ("a/notes.txt", "failwith"); ("two.ml", "") ] @@ fun dir ->
  lines_with "failwith" (files ~ending:".ml" dir) = [ dir ^ "/a/one.ml:2: let y = failwith \"no\"" ]
  && match files "nowhere" with _ -> false | exception Check.Check_failed m -> Hunt_unit.contains m "nowhere"
