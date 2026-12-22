(* dune runs an action in <workspace>/_build/<context>/<dir>, or in a sandbox below
   _build/.sandbox/<hash>/<context>/<dir>. Any folder named _build… counts (dune's --build-dir). *)

let split cwd =
  match Text.index_of cwd "/_build" with
  | None -> None
  | Some i ->
    let root_end = Option.value (String.index_from_opt cwd (i + 1) '/') ~default:(String.length cwd) in
    let below = String.split_on_char '/' (String.sub cwd root_end (String.length cwd - root_end)) |> List.filter (( <> ) "") in
    let dir = match below with ".sandbox" :: _ :: _ :: dir | _ :: dir -> dir | [] -> [] in
    Some (String.sub cwd 0 i, String.sub cwd 0 root_end, String.concat "/" dir)

let here = lazy (split (Sys.getcwd ()))
let root () = Option.map (fun (_, root, _) -> root) (Lazy.force here)
let workspace () = Option.map (fun (w, _, _) -> w) (Lazy.force here)

let kept_dir () =
  Option.map
    (fun (workspace, root, dir) ->
      let cwd = Sys.getcwd () in
      let below = String.sub cwd (String.length root) (String.length cwd - String.length root) in
      let context = match List.filter (( <> ) "") (String.split_on_char '/' below) with ".sandbox" :: _ :: c :: _ | c :: _ -> c | [] -> "default" in
      let n = String.length workspace + 1 in
      String.concat "/" [ String.sub root n (String.length root - n); context; dir ])
    (Lazy.force here)

let source_dir () =
  match Lazy.force here with Some (w, _, "") -> w | Some (w, _, dir) -> w ^ "/" ^ dir | None -> Sys.getcwd ()

(* [file] is relative to the workspace, the process sits in one of its folders: the file is one of its own
   suffixes from here *)
let find_source file =
  let rec try_suffix f =
    if Sys.file_exists f && not (Sys.is_directory f) then Some f
    else match String.index_opt f '/' with Some i -> try_suffix (String.sub f (i + 1) (String.length f - i - 1)) | None -> None
  in
  if file = "" then None else try_suffix file

let in_source_dir path = if String.starts_with ~prefix:"/" path then path else source_dir () ^ "/" ^ path

let rec mkdirs dir =
  if dir <> "" && dir <> "/" && not (Sys.file_exists dir) then begin
    (match String.rindex_opt dir '/' with Some i -> mkdirs (String.sub dir 0 i) | None -> ());
    try Sys.mkdir dir 0o755 with Sys_error _ when Sys.file_exists dir -> ()
  end

let write path content =
  (match String.rindex_opt path '/' with Some i -> mkdirs (String.sub path 0 i) | None -> ());
  Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc content)

let read path = In_channel.with_open_bin path In_channel.input_all
