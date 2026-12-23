open Hunt_unit

let%test_unit "where dune runs a test" =
  let of_place (p : Build.place) = (p.workspace, p.root, p.dir, Build.outside_sandbox p) in
  let is what expected found = check_eq what ~expected:(Some expected) ~got:(Option.map of_place found) in
  let told = ("/w", "/out/default") in
  is "in its folder" ("/w", "/w/_build", "a/b", "_build/default/a/b") (Build.split "/w/_build/default/a/b");
  is "in a sandbox" ("/w", "/w/_build", "a", "_build/default/a") (Build.split "/w/_build/.sandbox/4f/default/a");
  is "in a build folder of another name" ("/w", "/w/_build-fast", "a", "_build-fast/default/a") (Build.split "/w/_build-fast/default/a");
  is "in one elsewhere" ("/w", "/out", "a", "/out/default/a") (Build.split ~told "/out/default/a");
  is "in a sandbox of that" ("/w", "/out", "a", "/out/default/a") (Build.split ~told "/out/.sandbox/4f/default/a");
  is "told of another build" ("/v", "/v/_build", "a", "_build/default/a") (Build.split ~told "/v/_build/default/a");
  check "not by dune" (Build.split "/w/a" = None)

(* dune says the build folder as it was told, the system the current one without links: on macOS they differ below /tmp *)
let%test "behind a link" =
  with_files [ ("out/default/a/there", "") ] @@ fun dir ->
  Unix.symlink "out" (dir ^ "/link");
  let before = Sys.getcwd () in
  Fun.protect ~finally:(fun () -> Sys.chdir before) @@ fun () ->
  Sys.chdir (dir ^ "/link/default/a");
  with_env [ ("DUNE_SOURCEROOT", "/w"); ("INSIDE_DUNE", dir ^ "/link/default") ] (fun () -> Build.source_dir ()) = "/w/a"
