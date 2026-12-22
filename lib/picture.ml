module Build = Hunt_unit.Build

let system = lazy (match Unix.open_process_in "uname -s" |> fun ic -> let l = try input_line ic with End_of_file -> "" in ignore (Unix.close_process_in ic); l with
  | "Darwin" -> "macos" | "" -> String.lowercase_ascii Sys.os_type | other -> String.lowercase_ascii other)

(* what a failure leaves to look at: in the build folder, where nothing is committed by accident *)
let leftovers () = match Build.root () with Some root -> Filename.concat root ".hunt-screenshots" | None -> Filename.concat (Filename.get_temp_dir_name ()) "hunt-screenshots"

let save ~dir ~name png =
  let safe = String.map (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.') as c -> c | _ -> '_') name in
  let path = Filename.concat dir (safe ^ ".png") in
  match Build.write path png with () -> Ok path | exception Sys_error m -> Error m

let judge ~name ~tolerance ~take ~differ =
  Result.bind (take ()) @@ fun got ->
  let file = Build.in_source_dir (Printf.sprintf "screenshots/%s.%s.png" name (Lazy.force system)) in
  let accept = "accept it: HUNT_UPDATE=1 dune test" in
  let updating = Hunt_unit.Golden.updating () in
  let keep suffix png = let path = Filename.concat (leftovers ()) (name ^ suffix ^ ".png") in Build.write path png; path in
  match Build.read file with
  | expected when String.equal expected got -> Ok ()
  | exception Sys_error _ ->
    if updating then (Build.write file got; Ok ())
    else Error (Printf.sprintf "no picture %s yet; this one is in %s\n%s" (Filename.basename file) (keep "" got) accept)
  | expected ->
    Result.bind (differ expected got) @@ fun (share, where) ->
    if share <= tolerance then Ok ()
    else if updating then (Build.write file got; Ok ())
    else
      Error
        (Printf.sprintf "%.2f%% of the pixels differ from %s\n  now:        %s\n  difference: %s\n%s" (share *. 100.) file (keep "" got) (keep ".difference" where)
           accept)
