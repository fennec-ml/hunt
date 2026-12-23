(* The same program once more, for each worker: it has the same tests in the same order, so a number names a piece of work.
   The numbers wait in a pipe, and whoever is free takes the next. What came of them goes through a file. *)

type team = { queue : int; mutable members : (int * string) list }

(* Whose worker this is, and the file for its results. Read once: what the tests start is no worker. *)
let employed =
  let given = Env.get "HUNT_WORKER" in
  if given <> None then Sys_stubs.setenv "HUNT_WORKER" "";
  let read s = Option.map (fun i -> (int_of_string (String.sub s 0 i), String.sub s (i + 1) (String.length s - i - 1))) (String.index_opt s ' ') in
  Option.bind given read

let max_work = 4000 (* the smallest pipe buffer, in numbers of four bytes *)
let queue_fd = 3 (* a worker's end of the pipe *)
let can_have_some () = employed = None && !Cli.instead = None && Sys_stubs.cpus () > 1

let start work = { queue = Sys_stubs.queue (Array.of_list work); members = [] }
let take queue = match Sys_stubs.queue_take queue with -1 -> None | n -> Some n
let next team = take team.queue

let hire team =
  let results = Filename.temp_file "hunt-worker-" "" in
  Sys_stubs.setenv "HUNT_WORKER" (Printf.sprintf "%d %s" (Sys_stubs.getpid ()) results);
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
  match employed with
  | None -> false
  | Some (employer, file) ->
    (* nobody wants the results if that one was killed *)
    let is_wanted () = Sys_stubs.getppid () = employer in
    Out_channel.with_open_bin file (fun oc ->
        f
          ~next:(fun () -> if is_wanted () then take queue_fd else None)
          ~report:(fun r -> Marshal.to_channel oc r []; flush oc));
    if not (is_wanted ()) then Sys.remove file;
    true
