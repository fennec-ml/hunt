(* The same program once more, for each worker: it has the same tests in the same order, so a number names a piece of work.
   The numbers wait in a pipe, and whoever is free takes the next. What came of them goes through a file. *)

type team = { queue : int; mutable members : (int * string) list }

(* read once: what the tests start is no worker *)
let results_file =
  let f = Env.get "HUNT_WORKER" in
  if f <> None then Sys_stubs.setenv "HUNT_WORKER" "";
  f

let max_work = 4000 (* the smallest pipe buffer, in numbers of four bytes *)
let queue_fd = 3 (* a worker's end of the pipe *)
let can_have_some () = results_file = None && !Cli.instead = None && Sys_stubs.cpus () > 1

let start work = { queue = Sys_stubs.queue (Array.of_list work); members = [] }
let next team = match Sys_stubs.queue_take team.queue with -1 -> None | n -> Some n

let hire team =
  let results = Filename.temp_file "hunt-worker-" "" in
  Sys_stubs.setenv "HUNT_WORKER" results;
  let pid = Sys_stubs.worker Sys.executable_name Sys.argv team.queue in
  Sys_stubs.setenv "HUNT_WORKER" "";
  if pid > 0 then team.members <- (pid, results) :: team.members else Sys.remove results

let finish team =
  let results = ref [] and ended = ref [] in
  List.iter
    (fun (pid, file) ->
      (match Sys_stubs.wait pid with
       | 0 -> ()
       | status -> ended := (if status >= 256 then Printf.sprintf "signal %d" (status - 256) else Printf.sprintf "exit code %d" status) :: !ended);
      In_channel.with_open_bin file (fun ic ->
          let rec read () = match Marshal.from_channel ic with r -> results := r :: !results; read () | exception (End_of_file | Failure _) -> () in
          read ());
      Sys.remove file)
    team.members;
  Sys_stubs.queue_close team.queue;
  (!results, !ended)

let work f =
  match results_file with
  | None -> false
  | Some file ->
    Out_channel.with_open_bin file (fun oc ->
        f
          ~next:(fun () -> match Sys_stubs.queue_take queue_fd with -1 -> None | n -> Some n)
          ~report:(fun r -> Marshal.to_channel oc r []; flush oc));
    true
