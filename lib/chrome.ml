(* A Chrome of the run's own: started without a window, on a port it picks itself, with a profile made for it and removed
   after it. *)

exception No_browser of string

let executable p = match Unix.access p [ Unix.X_OK ] with () -> not (Sys.is_directory p) | exception Unix.Unix_error _ -> false

let find () =
  let on_path name = List.map (fun dir -> Filename.concat dir name) (String.split_on_char ':' (Option.value (Sys.getenv_opt "PATH") ~default:"")) in
  let usual =
    [ "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"; "/Applications/Chromium.app/Contents/MacOS/Chromium";
      "/Applications/Google Chrome Canary.app/Contents/MacOS/Google Chrome Canary"; "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge" ]
    @ List.concat_map on_path [ "google-chrome"; "google-chrome-stable"; "chromium"; "chromium-browser"; "chrome"; "microsoft-edge" ]
  in
  match Hunt_unit.Env.get "CHROME" with
  | Some p when executable p -> p
  | Some p -> raise (No_browser (Printf.sprintf "CHROME is %s, which is not a program" p))
  | None -> (
    match List.find_opt executable usual with
    | Some p -> p
    | None -> raise (No_browser "no Chrome or Chromium on this machine: install one, or set CHROME=/path/to/it"))

(* a CHROME that leads nowhere is a mistake, not a machine without one *)
let absent () = Hunt_unit.Env.get "CHROME" = None && match find () with _ -> false | exception No_browser _ -> true

let linux = Sys.file_exists "/proc"

(* A hidden tab costs a third of one with a window on macOS, and is no different to its page. On Linux it costs the same, and
   Chrome never takes a picture of it. *)
let hides_tabs ~headed = not (headed || linux)

let names ~internet =
  let here = "MAP *.test 127.0.0.1" in
  "--host-resolver-rules=" ^ if internet then here else here ^ ", MAP * ~NOTFOUND, EXCLUDE localhost, EXCLUDE *.localhost, EXCLUDE 127.0.0.1, EXCLUDE [::1]"

let arguments ~headed ~internet ~profile =
  (if headed then [] else [ "--headless=new"; "--hide-scrollbars"; "--mute-audio" ])
  (* a container has no user namespaces for the sandbox; the pages are the project's own *)
  @ (if linux then [ "--no-sandbox"; "--disable-dev-shm-usage" ] else [])
  @ [ "--disable-gpu"; "--no-first-run"; "--no-default-browser-check"; "--disable-background-networking"; "--disable-extensions"; "--disable-sync";
      "--disable-component-update"; "--disable-default-apps"; "--lang=en-US"; "--accept-lang=en-US";
      (* The pages of a browser context share one process, whatever site they show: starting one is most of what a short test
         would wait for (see [Cdp_backend.Context]). Contexts never share. *)
      "--renderer-process-limit=1"; "--disable-site-isolation-trials";
      "--disable-features=Translate,MediaRouter,OptimizationHints,IsolateOrigins,site-per-process,SpareRendererForSitePerProcess";
      (* a page nobody looks at runs at full speed all the same *)
      "--disable-background-timer-throttling"; "--disable-backgrounding-occluded-windows"; "--disable-renderer-backgrounding";
      "--password-store=basic"; "--use-mock-keychain"; "--force-color-profile=srgb"; "--force-device-scale-factor=1"; "--window-size=1280,800";
      names ~internet; "--remote-debugging-port=0"; "--user-data-dir=" ^ profile; "about:blank" ]

(* the session of the browser itself *)
let launch ~sw ~(env : Eio_unix.Stdenv.base) ~headed ~internet () =
  let binary = find () in
  let profile = Leftovers.folder "chrome" in
  let log = Filename.concat profile "output.log" in
  let process = Process.start ~log (binary :: arguments ~headed ~internet ~profile) in
  Eio.Switch.on_release sw (fun () ->
      Process.kill process;
      (* a helper of the browser may still be writing as it dies *)
      let rec remove tries = try Leftovers.remove profile with Unix.Unix_error _ | Sys_error _ -> if tries > 0 then (Unix.sleepf 0.02; remove (tries - 1)) in
      remove 20);
  (* two lines, written when the browser is ready: the port, and where to connect *)
  let ready () =
    match String.split_on_char '\n' (Hunt_unit.Build.read (Filename.concat profile "DevToolsActivePort")) with
    | port :: path :: _ when path <> "" -> Option.map (fun port -> (port, String.trim path)) (int_of_string_opt (String.trim port))
    | _ | (exception Sys_error _) -> None
  in
  let deadline = Hunt_unit.Moment.passed () +. 30. in
  let rec wait () =
    match ready () with
    | Some r -> r
    | None ->
      if not (Process.alive process) then raise (No_browser (Printf.sprintf "%s ended at once:\n%s" binary (Process.tail (Process.output process))));
      if Hunt_unit.Moment.passed () > deadline then raise (No_browser (binary ^ " was not ready after 30 s"));
      Ambient.sleep 0.005;
      wait ()
  in
  let port, path = wait () in
  Cdp.connect ~sw ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env) ~port ~path
