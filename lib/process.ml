type input = Nothing | Text of string | Pipe | Terminal

external spawn : string array -> string array -> string -> int * int * string * string -> int = "hunt_spawn"
external terminal : int -> int -> Unix.file_descr * Unix.file_descr = "hunt_terminal"

(* our end of what it reads; a terminal belongs to the thread that records it, which says when it is done *)
type writer = No_writer | To_pipe of Unix.file_descr | To_terminal of Unix.file_descr * bool Atomic.t

type t = {
  pid : int;
  argv : string list;
  log : string;
  mutable input : writer;
  mutable status : Unix.process_status option;
  mutable read : string;  (* of the log, so far *)
}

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

(* what a program writes to its terminal goes on to the log; a thread, for the test may be doing anything *)
let record terminal log =
  let over = Atomic.make false in
  let copy () =
    let out = Unix.openfile log [ O_WRONLY; O_CREAT; O_APPEND; O_CLOEXEC ] 0o644 and b = Bytes.create 4096 in
    let rec go () = match Unix.read terminal b 0 4096 with
      | 0 -> ()
      | n -> ignore (Unix.write out b 0 n); go ()
      | exception Unix.Unix_error (EINTR, _, _) -> go ()
      | exception Unix.Unix_error _ -> ()
    in
    go ();
    Unix.close out;
    Atomic.set over true;
    Unix.close terminal
  in
  ignore (Thread.create copy ());
  To_terminal (terminal, over)

let no_descriptor : Unix.file_descr = Obj.magic (-1 : int) (* what the stub takes: a descriptor is a number on Unix *)

(* the program's stdin, the program's output if it is no file, and our end *)
let prepare input ~log =
  let pipe () = let theirs, ours = Unix.pipe ~cloexec:true () in (theirs, no_descriptor, To_pipe ours) in
  match input with
  | Nothing -> (no_descriptor, no_descriptor, No_writer)
  | Text s ->
    let file = log ^ ".in" in
    Hunt_unit.Build.write file s;
    (Unix.openfile file [ O_RDONLY; O_CLOEXEC ] 0, no_descriptor, No_writer)
  | Pipe -> pipe ()
  | Terminal -> let ours, theirs = terminal 80 24 in (theirs, theirs, record ours log)

let start ?(env = []) ?(cwd = ".") ?(input = Nothing) ?(errors = "") ~log argv =
  Lazy.force guard;
  if argv = [] then invalid_arg "hunt: an empty command";
  let stdin, output, ours = prepare input ~log in
  let number : Unix.file_descr -> int = Obj.magic in
  Fun.protect ~finally:(fun () -> if stdin <> no_descriptor then Unix.close stdin) @@ fun () ->
  match spawn (Array.of_list (locate (List.hd argv) :: List.tl argv)) (environment env) cwd (number stdin, number output, log, errors) with
  | pid ->
    Hashtbl.replace live pid ();
    { pid; argv; log; input = ours; status = None; read = "" }
  | exception Unix.Unix_error (e, _, _) -> failwith (Printf.sprintf "cannot start %s: %s" (List.hd argv) (Unix.error_message e))

(* its last words may still be on their way from the terminal to the log *)
let last_words t =
  let rec wait n = match t.input with To_terminal (_, over) when n > 0 && not (Atomic.get over) -> Thread.delay 0.001; wait (n - 1) | _ -> () in
  wait 500

let status t =
  (if t.status = None then
     match Unix.waitpid [ Unix.WNOHANG ] t.pid with
     | 0, _ -> ()
     | _, s -> last_words t; t.status <- Some s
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

let send t s =
  let gone why = failwith (Printf.sprintf "%s takes no input any more: %s" (String.concat " " t.argv) why) in
  match t.input with
  | No_writer -> invalid_arg "hunt: this program was started without anything to send to; say ~input:Pipe or ~input:Terminal"
  | To_terminal (_, over) when Atomic.get over -> gone "it has ended"
  | To_pipe fd | To_terminal (fd, _) -> (
    let was = if Sys.unix then Some (Sys.signal Sys.sigpipe Signal_ignore) else None in
    Fun.protect ~finally:(fun () -> Option.iter (Sys.set_signal Sys.sigpipe) was) @@ fun () ->
    try ignore (Unix.write_substring fd s 0 (String.length s))
    with Unix.Unix_error (e, _, _) -> gone (Unix.error_message e))

(* a person ends their input with Control-D *)
let close_input t =
  match t.input with
  | To_pipe fd -> t.input <- No_writer; (try Unix.close fd with Unix.Unix_error _ -> ())
  | To_terminal (_, over) -> if not (Atomic.get over) then send t "\004"
  | No_writer -> ()

let signal t s = if alive t then try Unix.kill t.pid s with Unix.Unix_error _ -> ()

let rec wait_until ~deadline ~sleep t =
  alive t && (Unix.gettimeofday () < deadline) && (sleep 0.005; wait_until ~deadline ~sleep t)

(* what the leader started may outlive it, so the group is killed even when the leader is gone *)
let kill t =
  kill_group t.pid Sys.sigkill;
  while alive t do Unix.sleepf 0.001 done;
  Hashtbl.remove live t.pid;
  match t.input with To_pipe _ -> close_input t | _ -> ()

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
