type ready = Listening | Answers of string | Prints of string

type t =
  | Running of { url : string; endpoints : (string * string) list }
  | Command of {
      argv : int -> string list;
      env : int -> (string * string) list;
      cwd : string option;
      ready : ready;
      endpoints : int -> (string * string) list;
      https : bool;
      timeout : float;
      at_time : string option;
    }
  | Prepared of { folder : string Eio.Lazy.t; app : string -> t }

type instance = { url : Url.t; endpoints : (string * string) list; process : Process.t option }

(* an app that is not on this machine needs the internet, and so do its pages *)
let elsewhere = ref false

let is_here host = List.mem host [ "localhost"; "127.0.0.1"; "[::1]"; "::1"; "0.0.0.0" ] || String.ends_with ~suffix:".localhost" host || String.ends_with ~suffix:".test" host

let at ?(endpoints = []) url =
  if not (is_here (Url.parse url).host) then elsewhere := true;
  Running { url; endpoints }

let command ?at_time ?(env = fun _ -> []) ?cwd ?(ready = Listening) ?(endpoints = fun _ -> []) ?(https = false) ?(timeout = 30.) argv =
  Command { argv; env; cwd; ready; endpoints; https; timeout; at_time }

(* Where the file system can, a copy shares its content with the original until one of them changes. *)
let clone from to_ =
  let cp options =
    let log = Leftovers.file "app" ~suffix:".log" in
    let p = Process.start ~log (("cp" :: options) @ [ from ^ "/."; to_ ]) in
    while Process.alive p do Ambient.sleep 0.001 done;
    Leftovers.ended p.pid;
    Leftovers.remove log;
    Process.status p = Some (WEXITED 0)
  in
  let sharing = if Lazy.force Process.macos then [ "-cR" ] else [ "-R"; "--reflink=auto" ] in
  if not (cp sharing || cp [ "-R" ]) then failwith ("cannot copy " ^ from)

let prepared fill app =
  let folder = Eio.Lazy.from_fun ~cancel:`Protect (fun () ->
      let dir = Leftovers.folder "app" in
      fill dir;
      dir)
  in
  Prepared { folder; app }

(* ── the contract with a harness ── *)

let env_url = "HUNT_URL"
let env_endpoints = "HUNT_ENDPOINTS"
let encode_endpoints pairs = String.concat " " (List.map (fun (name, url) -> name ^ "=" ^ url) pairs)

let decode_endpoints s =
  List.filter_map
    (fun word -> Option.map (fun i -> (String.sub word 0 i, String.sub word (i + 1) (String.length word - i - 1))) (String.index_opt word '='))
    (String.split_on_char ' ' s)

let from_environment () =
  Option.map
    (fun url -> at url ~endpoints:(match Hunt_unit.Env.get env_endpoints with Some s -> decode_endpoints s | None -> []))
    (Hunt_unit.Env.get env_url)

let endpoint known name =
  match List.assoc_opt name known with
  | Some url -> Ok url
  | None ->
    let names = match known with [] -> "this app declares none" | _ -> "known: " ^ String.concat ", " (List.map fst known) in
    Error (Printf.sprintf "no endpoint %S (%s)" name names)

(* ── starting one ── *)

let answers net (u : Url.t) path =
  match Http_client.request ~net u ~meth:"GET" ~path () with
  | r -> r.status < 500
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception _ -> false

let wait_ready ~net ~timeout ~process (u : Url.t) ready =
  let deadline = Hunt_unit.Moment.passed () +. timeout in
  let evidence () = match process with Some p -> "\n" ^ Process.tail (Process.output p) | None -> "" in
  let is_ready () =
    match ready, process with
    | Prints s, Some p -> Hunt_unit.Text.contains (Process.output p) s
    | Answers path, _ -> answers net u path
    | (Listening | Prints _), _ -> Http_client.reachable ~net u
  in
  let rec wait pause =
    if is_ready () then ()
    else if match process with Some p -> not (Process.alive p) | None -> false then
      failwith
        (Printf.sprintf "the app ended before it was ready%s%s"
           (match Option.bind process Process.status with Some s -> ", with " ^ Process.ending s | None -> "") (evidence ()))
    else if Hunt_unit.Moment.passed () > deadline then failwith (Printf.sprintf "nothing ready at %s after %.0f s%s" (Url.origin u) timeout (evidence ()))
    else begin
      Ambient.sleep pause;
      wait (Float.min 0.05 (pause *. 1.5))
    end
  in
  wait 0.002

let rec with_instance ?(timeout = 30.) app f =
  Ambient.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  match app with
  | Prepared { folder; app } ->
    let folder = Eio.Lazy.force folder and own = Leftovers.folder "app" in
    Fun.protect ~finally:(fun () -> Leftovers.remove own) (fun () -> clone folder own; with_instance ~timeout (app own) f)
  | Running { url; endpoints } ->
    let url = Url.parse url in
    wait_ready ~net ~timeout ~process:None url Listening;
    f { url; endpoints; process = None }
  | Command { argv; env; cwd; ready; endpoints; https; timeout; at_time } ->
    let rec on_a_port tries =
      let port = Ambient.free_port () in
      let log = Leftovers.file "app" ~suffix:".log" in
      let process = Process.start ?at_time ~env:(("PORT", string_of_int port) :: env port) ?cwd ~log (argv port) in
      let url = Url.parse (Url.local ~https port) in
      let result =
        Fun.protect
          ~finally:(fun () -> Process.kill process; Leftovers.remove log)
          (fun () ->
            match wait_ready ~net ~timeout ~process:(Some process) url ready with
            | () ->
              Process.clock_arrived process;
              Some (f { url; endpoints = endpoints port; process = Some process })
            (* another program was quicker *)
            | exception Failure _ when tries > 1 && (not (Process.alive process)) && not (Ambient.is_free port) -> None)
      in
      match result with Some v -> v | None -> on_a_port (tries - 1)
    in
    on_a_port 5

let moved instance = Option.bind instance.process Process.moved

let advance instance seconds =
  match instance.process with
  | Some p -> Process.advance p seconds
  | None -> failwith "this app was not started here, so its clock is not ours to move"

let is_started = function Command _ | Prepared _ -> true | Running _ -> false

let%test "endpoints survive the environment" =
  let pairs = [ ("web", "http://localhost:8201"); ("desk", "http://localhost:8202/a=b") ] in
  decode_endpoints (encode_endpoints pairs) = pairs && decode_endpoints "" = []

let%test "a wrong endpoint name lists the right ones" =
  match endpoint [ ("press", "http://x"); ("desk", "http://y") ] "nope" with
  | Error m -> Hunt_unit.contains m "nope" && Hunt_unit.contains m "press, desk"
  | Ok _ -> false
