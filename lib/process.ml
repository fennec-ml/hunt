type input = Nothing | Text of string | Pipe | Terminal

external spawn : string array -> string array -> string -> int * int * string * string -> int = "hunt_spawn"
external terminal : int -> int -> Unix.file_descr * Unix.file_descr = "hunt_terminal"

(* our end of what it reads; a terminal belongs to the thread that records it, which says when it is done *)
type writer = No_writer | To_pipe of Unix.file_descr | To_terminal of Unix.file_descr * bool Atomic.t

(* the time of day it is told: a file it shares with us, how far that is from the real one, and whether a test asked for it *)
type clock = { file : string; mutable by : int; asked : bool }

type t = {
  clock : clock option;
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

(* ── its clock ──
   unit/hunt_clock.c as a library, which this program carries with it, loaded before the libraries of the one it starts. *)

let library =
  lazy
    (let file = Filename.temp_file "hunt-clock-" ".so" in
     at_exit (fun () -> try Sys.remove file with Sys_error _ -> ());
     Hunt_unit.Build.write file Clock_library.source;
     file)

let macos = lazy (Sys.file_exists "/usr/lib/dyld")
let preload = lazy (if Lazy.force macos then "DYLD_INSERT_LIBRARIES" else "LD_PRELOAD")

(* the clock, and the environment with it *)
let on_clock at_time ~log env =
  let is ~asked time =
    let clock = { file = log ^ ".clock"; by = Hunt_unit.Moment.offset_to time; asked } and shared = Bytes.make 16 '\000' in
    Bytes.set_int64_ne shared 0 (Int64.of_int clock.by);
    Hunt_unit.Build.write clock.file (Bytes.to_string shared);
    let name = Lazy.force preload in
    let others = match List.assoc_opt name env with Some _ as l -> l | None -> Sys.getenv_opt name in
    let libraries = Lazy.force library ^ Option.fold ~none:"" ~some:(( ^ ) ":") others in
    (Some clock, ("HUNT_CLOCK", clock.file) :: (name, libraries) :: List.remove_assoc name env)
  in
  match at_time, Lazy.force Hunt_unit.Moment.from_environment with
  | Some time, _ -> is ~asked:true (Hunt_unit.Moment.time time)
  | None, Some today -> is ~asked:false today
  | None, None -> (None, env)

let moved t = Option.map (fun c -> c.by) t.clock

let clock_arrived t =
  match t.clock with
  | Some c when c.asked && Sys.file_exists c.file && (Hunt_unit.Build.read c.file).[8] = '\000' ->
    failwith
      (Printf.sprintf
         "at_time did not reach %s: the system keeps libraries from it. macOS does so for programs in /bin and /usr/bin and for what they start \
          (sh, env, a script), Linux for one linked statically. Start the program itself"
         (List.hd t.argv))
  | _ -> ()

let advance t seconds =
  match t.clock with
  | None -> failwith (Printf.sprintf "%s has the clock of this machine, which goes its own way. Start it with ~at_time to move its clock" (List.hd t.argv))
  | Some c ->
    clock_arrived t;
    c.by <- c.by + int_of_float (seconds *. 1e9);
    let b = Bytes.create 8 in
    Bytes.set_int64_ne b 0 (Int64.of_int c.by);
    let fd = Unix.openfile c.file [ O_WRONLY; O_CLOEXEC ] 0 in
    Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> ignore (Unix.write fd b 0 8))

let start ?at_time ?(env = []) ?(cwd = ".") ?(input = Nothing) ?(errors = "") ~log argv =
  Lazy.force guard;
  if argv = [] then invalid_arg "hunt: an empty command";
  let clock, env = on_clock at_time ~log env in
  let stdin, output, ours = prepare input ~log in
  let number : Unix.file_descr -> int = Obj.magic in
  Fun.protect ~finally:(fun () -> if stdin <> no_descriptor then Unix.close stdin) @@ fun () ->
  match spawn (Array.of_list (locate (List.hd argv) :: List.tl argv)) (environment env) cwd (number stdin, number output, log, errors) with
  | pid ->
    Hashtbl.replace live pid ();
    { clock; pid; argv; log; input = ours; status = None; read = "" }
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
  alive t && (Hunt_unit.Moment.passed () < deadline) && (sleep 0.005; wait_until ~deadline ~sleep t)

(* what the leader started may outlive it, so the group is killed even when the leader is gone *)
let kill t =
  kill_group t.pid Sys.sigkill;
  while alive t do Unix.sleepf 0.001 done;
  Hashtbl.remove live t.pid;
  Option.iter (fun c -> try Sys.remove c.file with Sys_error _ -> ()) t.clock;
  match t.input with To_pipe _ -> close_input t | _ -> ()

let stop ?(grace = 2.) ~sleep t =
  if alive t then begin
    kill_group t.pid Sys.sigterm;
    ignore (wait_until ~deadline:(Hunt_unit.Moment.passed () +. grace) ~sleep t)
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
