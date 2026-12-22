include Hunt_unit.Text

exception Timeout of string

type sandbox = { dir : string; mutable processes : proc list; mutable count : int }
and proc = { process : Process.t }

type result = { status : Unix.process_status; output : string; ms : float }
type response = Http_client.response = { status : int; headers : (string * string) list; body : string }

let dir sb = sb.dir
let check = Hunt_unit.check
let median_ms = Hunt_unit.median_ms

(* ── files ── *)

let path sb p = if Filename.is_relative p then Filename.concat sb.dir p else p
let write sb p content = Hunt_unit.Build.write (path sb p) content
let read sb p = Hunt_unit.Build.read (path sb p)
let exists sb p = Sys.file_exists (path sb p)

let rec copy_all from to_ =
  match (Unix.stat from).st_kind with
  | S_DIR -> Array.iter (fun f -> copy_all (Filename.concat from f) (Filename.concat to_ f)) (Sys.readdir from)
  | _ -> Hunt_unit.Build.write to_ (Hunt_unit.Build.read from); Unix.chmod to_ ((Unix.stat from).st_perm lor 0o200)

let copy sb from to_ = copy_all from (path sb to_)

let rm sb p = Leftovers.remove (path sb p)

let with_edit sb p transform f =
  let original = read sb p in
  Fun.protect ~finally:(fun () -> write sb p original) (fun () -> write sb p (transform original); f ())

(* ── waiting ── *)

let wait ~timeout ~what cond =
  let deadline = Hunt_unit.Moment.passed () +. timeout in
  let rec go pause =
    if not (cond ()) then
      if Hunt_unit.Moment.passed () > deadline then raise (Timeout (Printf.sprintf "%s: not within %g s" (what ()) timeout))
      else begin
        Ambient.sleep pause;
        go (Float.min 0.05 (pause *. 1.5))
      end
  in
  go 0.002

(* The line that called this module. None if that was a test's last expression: it left no trace, and what comes next is ours. *)
let caller () =
  let within prefix slot = match Printexc.Slot.name slot with Some name -> String.starts_with ~prefix name | None -> true in
  let slots = Option.fold ~none:[] ~some:Array.to_list (Printexc.backtrace_slots (Printexc.get_callstack 10)) in
  match List.find_opt (fun slot -> not (within "Hunt__System." slot)) slots with
  | Some slot when not (within "Hunt" slot) ->
    Option.map (fun (l : Printexc.location) -> Printf.sprintf "%s:%d" l.filename l.line_number) (Printexc.Slot.location slot)
  | _ -> None

let wait_until ?(timeout = 10.) cond =
  let from = caller () in
  wait ~timeout ~what:(fun () -> match from with Some at -> "the condition at " ^ at | None -> "wait_until's condition") cond
let port_open = Ambient.port_open
let wait_port ?(timeout = 10.) port = wait ~timeout ~what:(fun () -> Printf.sprintf "something listening on port %d" port) (fun () -> port_open port)
let free_port _ = Ambient.free_port ()

(* ── processes ── *)

let command p = String.concat " " p.process.argv
let output p = Process.output p.process
let pid p = p.process.pid
let alive p = Process.alive p.process
let signal p s = Process.signal p.process s

type input = Process.input = Nothing | Text of string | Pipe | Terminal

let spawn sb ?at_time ?env ?cwd ?input ?stderr argv =
  sb.count <- sb.count + 1;
  let log = Filename.concat sb.dir (Printf.sprintf ".process-%d.log" sb.count) in
  let p = { process = Process.start ?at_time ?env ~cwd:(Option.fold ~none:sb.dir ~some:(path sb) cwd) ?input ?errors:(Option.map (path sb) stderr) ~log argv } in
  sb.processes <- p :: sb.processes;
  p

let send p = Process.send p.process
let close_input p = Process.close_input p.process
let advance p seconds = Process.advance p.process seconds
let stop p = Process.stop ~sleep:Ambient.sleep p.process

let wait_exit p ?(timeout = 30.) () =
  wait ~timeout ~what:(fun () -> command p ^ " to end") (fun () -> not (alive p));
  Process.clock_arrived p.process;
  Option.get (Process.status p.process)

(* a wait on what a process does is over when the process is *)
let wait_process p ~timeout ~what cond =
  wait ~timeout ~what (fun () ->
      cond () || if alive p then false else if cond () then true else failwith (Printf.sprintf "%s ended before %s" (command p) (what ())))

let wait_output p ?(timeout = 10.) text = wait_process p ~timeout ~what:(fun () -> Printf.sprintf "%S in its output" text) (fun () -> contains (output p) text)
let wait_ready p ~port ?(timeout = 30.) () = wait_process p ~timeout ~what:(fun () -> Printf.sprintf "listening on port %d" port) (fun () -> port_open port)

let run_cmd sb ?at_time ?env ?cwd ?stdin ?stderr ?(timeout = 120.) argv =
  let started = Hunt_unit.Moment.passed () in
  let p = spawn sb ?at_time ?env ?cwd ?input:(Option.map (fun s -> Text s) stdin) ?stderr argv in
  let status = wait_exit p ~timeout () in
  Process.kill p.process;
  { status; output = output p; ms = (Hunt_unit.Moment.passed () -. started) *. 1000. }

let ending = function
  | Unix.WEXITED n -> Printf.sprintf "exit code %d" n
  | WSIGNALED _ | WSTOPPED _ -> "a signal"

let succeed sb ?at_time ?env ?cwd ?stdin ?stderr ?timeout argv =
  let r = run_cmd sb ?at_time ?env ?cwd ?stdin ?stderr ?timeout argv in
  if r.status <> WEXITED 0 then failwith (Printf.sprintf "%s: %s" (String.concat " " argv) (ending r.status));
  r.output

let refuse sb ?at_time ?env ?cwd ?stdin ?stderr ?timeout ?code argv =
  let r = run_cmd sb ?at_time ?env ?cwd ?stdin ?stderr ?timeout argv in
  (match r.status, code with
   | WEXITED n, None when n <> 0 -> ()
   | WEXITED n, Some c when n = c -> ()
   | status, _ ->
     let wanted = match code with Some c -> Printf.sprintf "exit code %d" c | None -> "a failure" in
     failwith (Printf.sprintf "%s: %s, expected %s" (String.concat " " argv) (ending status) wanted));
  r.output

(* ── HTTP ── *)

let request ?host ?(headers = []) ?(meth = "GET") ?(body = "") port path =
  Ambient.run @@ fun env ->
  let headers = match host with Some h -> ("Host", h) :: headers | None -> headers in
  Http_client.request ~net:(Eio.Stdenv.net env) (Url.parse (Url.local port)) ~meth ~path ~headers ~body ()

let header (r : response) name = Http_client.find name r.headers
let json_field (r : response) name = match Expect.find_json name r with Some v -> Some (Expect.plain v) | None | (exception Failure _) -> None

(* ── scenarios ── *)

let tier = "system"

(* memory where there is some: a scenario writes files only to have them gone a moment later *)
let base =
  lazy
    ((* a container has it, but mounted so that no program in it can be started *)
     let mounted_noexec () =
       match Hunt_unit.Build.read "/proc/mounts" with
       | mounts -> List.exists (fun l -> Hunt_unit.contains l " /dev/shm " && Hunt_unit.contains l "noexec") (String.split_on_char '\n' mounts)
       | exception Sys_error _ -> false
     in
     match Unix.access "/dev/shm" [ Unix.W_OK; Unix.X_OK ] with
     | () when not (mounted_noexec ()) -> "/dev/shm"
     | () | (exception Unix.Unix_error _) -> Filename.get_temp_dir_name ())

let evidence sb =
  List.rev sb.processes
  |> List.filter_map (fun p ->
         match String.trim (output p) with
         | "" -> None
         | text -> Some (Printf.sprintf "\noutput of %s:\n%s" (command p) (Process.tail text)))
  |> String.concat ""

let register ~manual case body =
  Scenario.add ~tier ~manual ~needs_app:false case (fun w _ section ->
      let started = Hunt_unit.Moment.passed () in
      let sb = { dir = Leftovers.folder ~within:(Lazy.force base) "system"; processes = []; count = 0 } in
      let finish ~keep = List.iter (fun p -> Process.kill p.process) sb.processes; if keep then Leftovers.keep sb.dir else Leftovers.remove sb.dir in
      match Scenario.limited w case ~default:300. (fun () -> body sb) with
      | () ->
        finish ~keep:false;
        Reporter.case section ~tier ~case ~ms:((Hunt_unit.Moment.passed () -. started) *. 1000.) Passed
      | exception e ->
        let ms = (Hunt_unit.Moment.passed () -. started) *. 1000. in
        let skipped = match e with Hunt_unit.Skipped why -> Some why | _ -> None in
        let keep = skipped = None && Hunt_unit.Env.on "HUNT_KEEP_FAILED" in
        let why = match e with Timeout m -> m | e -> Scenario.explain e in
        let detail = why ^ evidence sb ^ if keep then "\nkept: " ^ sb.dir else "" in
        finish ~keep;
        (match e with Eio.Cancel.Cancelled _ -> raise e | _ -> ());
        Reporter.case section ~tier ~case ~ms (match skipped with Some why -> Skipped why | None -> Failed detail))

let test ?(manual = false) name body = register ~manual (Hunt_unit.by_hand name) body

module Ppx = struct
  let test = register ~manual:false
  let manual = register ~manual:true
end
