external spawn : string array -> string array -> string -> string -> int = "hunt_spawn"

type t = { pid : int; argv : string list; log : string; mutable status : Unix.process_status option; mutable read : string  (* of the log, so far *) }

(* every session still running, killed whatever way the runner ends short of SIGKILL *)
let live : (int, unit) Hashtbl.t = Hashtbl.create 8

let kill_group pid signal = try Unix.kill (-pid) signal with Unix.Unix_error _ -> ()

let guard =
  lazy
    (at_exit (fun () -> Hashtbl.iter (fun pid () -> kill_group pid Sys.sigkill) live);
     let stop code = Sys.Signal_handle (fun _ -> exit code) in
     Sys.set_signal Sys.sigint (stop 130);
     Sys.set_signal Sys.sigterm (stop 143))

(* the given settings over the inherited ones *)
let environment extra =
  let name kv = match String.index_opt kv '=' with Some i -> String.sub kv 0 i | None -> kv in
  let kept = List.filter (fun kv -> not (List.mem_assoc (name kv) extra)) (Array.to_list (Unix.environment ())) in
  Array.of_list (List.map (fun (k, v) -> k ^ "=" ^ v) extra @ kept)

(* A program named by a relative path is looked for here, then beside the running test program: dune runs a test in
   its build folder, dune exec wherever you are. *)
let locate program =
  if not (String.contains program '/') || not (Filename.is_relative program) then program
  else
    let here = Filename.concat (Sys.getcwd ()) program in
    let folder = Filename.dirname Sys.executable_name in
    let folder = if Filename.check_suffix folder ".inline-tests" then Filename.dirname folder else folder in
    let beside = Filename.concat folder program in
    let beside = if Filename.is_relative beside then Filename.concat (Sys.getcwd ()) beside else beside in
    if (not (Sys.file_exists here)) && Sys.file_exists beside then beside else here

let start ?(env = []) ?(cwd = ".") ~log argv =
  Lazy.force guard;
  if argv = [] then invalid_arg "hunt: an empty command";
  match spawn (Array.of_list (locate (List.hd argv) :: List.tl argv)) (environment env) cwd log with
  | pid ->
    Hashtbl.replace live pid ();
    { pid; argv; log; status = None; read = "" }
  | exception Unix.Unix_error (e, _, _) -> failwith (Printf.sprintf "cannot start %s: %s" (List.hd argv) (Unix.error_message e))

let status t =
  (if t.status = None then
     match Unix.waitpid [ Unix.WNOHANG ] t.pid with
     | 0, _ -> ()
     | _, s -> t.status <- Some s
     | exception Unix.Unix_error (Unix.ECHILD, _, _) -> t.status <- Some (Unix.WEXITED 255)
     | exception Unix.Unix_error (Unix.EINTR, _, _) -> ());
  t.status

let alive t = status t = None

(* a wait asks again and again, and a log only ever grows *)
let output t =
  (try
     let known = String.length t.read in
     if (Unix.stat t.log).st_size > known then
       In_channel.with_open_bin t.log (fun ic -> In_channel.seek ic (Int64.of_int known); t.read <- t.read ^ In_channel.input_all ic)
   with Sys_error _ | Unix.Unix_error _ -> ());
  t.read

let signal t s = if alive t then try Unix.kill t.pid s with Unix.Unix_error _ -> ()

let rec wait_until ~deadline ~sleep t =
  alive t && (Unix.gettimeofday () < deadline) && (sleep 0.005; wait_until ~deadline ~sleep t)

(* what the leader started may outlive it, so the group is killed even when the leader is gone *)
let kill t =
  kill_group t.pid Sys.sigkill;
  while alive t do Unix.sleepf 0.001 done;
  Hashtbl.remove live t.pid

let stop ?(grace = 2.) ~sleep t =
  if alive t then begin
    kill_group t.pid Sys.sigterm;
    ignore (wait_until ~deadline:(Unix.gettimeofday () +. grace) ~sleep t)
  end;
  kill t

let tail ?(max = 2000) s =
  let n = String.length s in
  if n <= max then s else "..." ^ String.sub s (n - max) max

let rec remove p =
  match (Unix.lstat p).st_kind with
  | Unix.S_DIR ->
    Array.iter (fun f -> remove (Filename.concat p f)) (Sys.readdir p);
    Unix.rmdir p
  | _ -> Unix.unlink p
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()
