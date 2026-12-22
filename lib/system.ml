include Hunt_unit.Text

exception Timeout of string

type sandbox = { dir : string; mutable processes : proc list; mutable count : int }
and proc = { process : Process.t }

type result = { status : Unix.process_status; output : string; ms : float }
type response = Http_client.response = { status : int; headers : (string * string) list; body : string }

let dir sb = sb.dir
let check = Hunt_unit.check

(* ── files ── *)

let path sb p = if Filename.is_relative p then Filename.concat sb.dir p else p
let write sb p content = Hunt_unit.Build.write (path sb p) content
let read sb p = Hunt_unit.Build.read (path sb p)
let exists sb p = Sys.file_exists (path sb p)

let rm sb p = Process.remove (path sb p)

let with_edit sb p transform f =
  let original = read sb p in
  Fun.protect ~finally:(fun () -> write sb p original) (fun () -> write sb p (transform original); f ())

(* ── waiting ── *)

let wait ~timeout ~what cond =
  let deadline = Unix.gettimeofday () +. timeout in
  let rec go pause =
    if not (cond ()) then
      if Unix.gettimeofday () > deadline then raise (Timeout (Printf.sprintf "%s: not within %g s" (what ()) timeout))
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

let spawn sb ?env ?cwd argv =
  sb.count <- sb.count + 1;
  let log = Filename.concat sb.dir (Printf.sprintf ".process-%d.log" sb.count) in
  let p = { process = Process.start ?env ~cwd:(Option.value cwd ~default:sb.dir) ~log argv } in
  sb.processes <- p :: sb.processes;
  p

let stop p = Process.stop ~sleep:Ambient.sleep p.process

let wait_exit p ?(timeout = 30.) () =
  wait ~timeout ~what:(fun () -> command p ^ " to end") (fun () -> not (alive p));
  Option.get (Process.status p.process)

(* a wait on what a process does is over when the process is *)
let wait_process p ~timeout ~what cond =
  wait ~timeout ~what (fun () ->
      cond () || if alive p then false else if cond () then true else failwith (Printf.sprintf "%s ended before %s" (command p) (what ())))

let wait_output p ?(timeout = 10.) text = wait_process p ~timeout ~what:(fun () -> Printf.sprintf "%S in its output" text) (fun () -> contains (output p) text)
let wait_ready p ~port ?(timeout = 30.) () = wait_process p ~timeout ~what:(fun () -> Printf.sprintf "listening on port %d" port) (fun () -> port_open port)

let run_cmd sb ?env ?cwd ?(timeout = 120.) argv =
  let started = Unix.gettimeofday () in
  let p = spawn sb ?env ?cwd argv in
  let status = wait_exit p ~timeout () in
  Process.kill p.process;
  { status; output = output p; ms = (Unix.gettimeofday () -. started) *. 1000. }

let succeed sb ?env ?cwd ?timeout argv =
  let r = run_cmd sb ?env ?cwd ?timeout argv in
  match r.status with
  | Unix.WEXITED 0 -> r.output
  | status ->
    let how = match status with WEXITED n -> Printf.sprintf "exit code %d" n | WSIGNALED _ | WSTOPPED _ -> "a signal" in
    failwith (Printf.sprintf "%s: %s" (String.concat " " argv) how)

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
let base = lazy (match Unix.access "/dev/shm" [ Unix.W_OK; Unix.X_OK ] with () -> "/dev/shm" | exception Unix.Unix_error _ -> Filename.get_temp_dir_name ())

let evidence sb =
  List.rev sb.processes
  |> List.filter_map (fun p ->
         match String.trim (output p) with
         | "" -> None
         | text -> Some (Printf.sprintf "\noutput of %s:\n%s" (command p) (Process.tail text)))
  |> String.concat ""

let register ~manual case body =
  Scenario.add ~tier ~manual ~needs_app:false case (fun w _ section ->
      let started = Unix.gettimeofday () in
      let sb = { dir = Filename.temp_dir ~temp_dir:(Lazy.force base) "hunt-" ""; processes = []; count = 0 } in
      let finish ~keep = List.iter (fun p -> Process.kill p.process) sb.processes; if not keep then Process.remove sb.dir in
      match Scenario.limited w case ~default:300. (fun () -> body sb) with
      | () ->
        finish ~keep:false;
        Reporter.case section ~tier ~case ~ms:((Unix.gettimeofday () -. started) *. 1000.) Passed
      | exception e ->
        let ms = (Unix.gettimeofday () -. started) *. 1000. in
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
