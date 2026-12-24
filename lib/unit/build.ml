(* dune runs an action in <workspace>/_build/<context>/<dir>, or in a sandbox below
   _build/.sandbox/<hash>/<context>/<dir>. The build folder can have any name and place (--build-dir): dune tells its
   actions where the context and the workspace are. A test program that is started by hand is not told, and goes by a
   folder named _build…. *)

type place = { workspace : string; root : string; context : string; dir : string }

let ( / ) a b = if a = "" then b else if b = "" then a else a ^ "/" ^ b
let parent f = match String.rindex_opt f '/' with Some i -> String.sub f 0 i | None -> ""
let after prefix s = String.sub s (String.length prefix) (String.length s - String.length prefix)

let split ?told cwd =
  let at workspace root =
    let below = List.filter (( <> ) "") (String.split_on_char '/' (after root cwd)) in
    let context, dir = match below with ".sandbox" :: hash :: c :: dir -> (".sandbox" / hash / c, dir) | c :: dir -> (c, dir) | [] -> ("", []) in
    Some { workspace; root; context = root / context; dir = String.concat "/" dir }
  in
  match told with
  | Some (workspace, context) when String.starts_with ~prefix:(parent context ^ "/") cwd -> at workspace (parent context)
  | _ ->
    Option.bind (Text.index_of cwd "/_build") (fun i ->
        at (String.sub cwd 0 i) (String.sub cwd 0 (Option.value (String.index_from_opt cwd (i + 1) '/') ~default:(String.length cwd))))

(* dune says them as they were said to it, and that way may go through a link: on macOS /tmp is one. The current folder has none in it. *)
let here () =
  let told =
    match (Env.get "DUNE_SOURCEROOT", Env.get "INSIDE_DUNE") with
    | Some workspace, Some context -> Some (Sys_stubs.real_path workspace, Sys_stubs.real_path context)
    | _ -> None
  in
  split ?told (Sys.getcwd ())

let root () = Option.map (fun p -> p.root) (here ())
let workspace () = Option.map (fun p -> p.workspace) (here ())

let outside_sandbox p =
  let inside = p.workspace ^ "/" and context = List.nth (List.rev (String.split_on_char '/' p.context)) 0 in
  (if String.starts_with ~prefix:inside p.root then after inside p.root else p.root) / context / p.dir

let kept_dir () = Option.map outside_sandbox (here ())

let source_dir () = match here () with Some p -> p.workspace / p.dir | None -> Sys.getcwd ()

let is_file f = Sys.file_exists f && not (Sys.is_directory f)
let is_ours file = is_file (match here () with Some p -> p.workspace / file | None -> file)

(* [file] is relative to the workspace. dune's copy of it, or without dune one of its own suffixes from here. *)
let find_source file =
  let rec try_suffix f =
    if is_file f then Some f
    else match String.index_opt f '/' with Some i -> try_suffix (String.sub f (i + 1) (String.length f - i - 1)) | None -> None
  in
  match here () with
  | _ when file = "" -> None
  | Some p when is_file (p.context / file) -> Some (p.context / file)
  | _ -> try_suffix file

let in_source_dir path = if String.starts_with ~prefix:"/" path then path else source_dir () / path

let rec mkdirs dir =
  if dir <> "" && dir <> "/" && not (Sys.file_exists dir) then begin
    mkdirs (parent dir);
    try Sys.mkdir dir 0o755 with Sys_error _ when Sys.file_exists dir -> ()
  end

let write path content =
  mkdirs (parent path);
  Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc content)

let read path = In_channel.with_open_bin path In_channel.input_all

(* ── the library a source file belongs to: the nearest folder with a dune file ── *)

type library = { folder : string; own_runner : bool }

let library_of =
  let known = Hashtbl.create 16 in
  let rec up workspace dir =
    match read (workspace / dir / "dune") with
    | dune -> { folder = dir; own_runner = Text.contains dune "(inline_tests" }
    | exception Sys_error _ -> if dir = "" then { folder = ""; own_runner = false } else up workspace (parent dir)
  in
  fun ~workspace file ->
    let dir = parent file in
    match Hashtbl.find_opt known dir with
    | Some l -> l
    | None -> let l = up workspace dir in Hashtbl.add known dir l; l

(* asked for every test, answered once a file *)
let has_own_runner =
  let answer file = match here () with Some p -> (library_of ~workspace:p.workspace file).own_runner | None -> false in
  let last = ref ("", false) in
  fun file ->
    if fst !last <> file then last := (file, answer file);
    snd !last

let enter_library =
  let last = ref "" in
  fun file ->
    if file <> !last then begin
      last := file;
      match here () with
      | Some p when file <> "" ->
        let folder = (library_of ~workspace:p.workspace file).folder in
        if folder <> p.dir && Sys.file_exists (p.context / folder) then Sys.chdir (p.context / folder)
      | _ -> ()
    end
