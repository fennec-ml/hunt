(* One lock file for the whole build, a byte for each CPU. A lock dies with its process, so a slot is never lost. *)

type t = int

let cpus = lazy (max 1 (Sys_stubs.cpus ()))
let file = lazy (match Build.root () with Some root -> Sys_stubs.lock_open (root ^ "/.hunt-slots") | None -> -1)
let held : (t, unit) Hashtbl.t = Hashtbl.create 8 (* the system does not say no to the process that holds it *)

let first f =
  let rec go i = if i >= Lazy.force cpus then None else if (not (Hashtbl.mem held i)) && f i then Some i else go (i + 1) in
  go 0

let take () =
  let slot = first (fun i -> Lazy.force file < 0 || Sys_stubs.slot_take (Lazy.force file) i) in
  Option.iter (fun i -> Hashtbl.replace held i ()) slot;
  slot

let give i =
  Hashtbl.remove held i;
  if Lazy.force file >= 0 then Sys_stubs.slot_give (Lazy.force file) i

let free () =
  let count = ref 0 in
  ignore (first (fun i -> if Lazy.force file < 0 || Sys_stubs.slot_free (Lazy.force file) i then incr count; false));
  !count

(* The program that a port is for may take long to have it, and until then it is free for others too. *)
let ports = lazy (match Build.root () with Some root -> Sys_stubs.lock_open (root ^ "/.hunt-ports") | None -> -1)
let given : (int, unit) Hashtbl.t = Hashtbl.create 8

let port p =
  (not (Hashtbl.mem given p)) && (Lazy.force ports < 0 || Sys_stubs.slot_take (Lazy.force ports) p) && (Hashtbl.replace given p (); true)
(* the first of them may be with another build *)
let%test "a port is given once" = List.exists (fun p -> port p && not (port p)) [ 1; 2; 3; 4; 5 ]

(* ── what the machine has left ── *)

type watch = { mutable reading : Budget_clock.reading; mutable ticks : int * int * int; mutable throttled : int }

let watch () = { reading = Budget_clock.read (); ticks = Sys_stubs.cpu_ticks (); throttled = Sys_stubs.throttled () }

(* a moment says nothing *)
let long_enough w = Budget_clock.ms w.reading (Budget_clock.read ()) >= 50.

let waiting w =
  if not (long_enough w) then 0.
  else begin
    let now = Budget_clock.read () in
    let share = Budget_clock.waited_share w.reading now in
    w.reading <- now;
    share
  end

let idle ~ours (idle, all, _) (idle', all', count) =
  if all' <= all then ours /. 2. (* it does not say *)
  else Float.min ours (float_of_int (count * (idle' - idle)) /. float_of_int (all' - all))
let%test "of two CPUs, as much as is idle" = idle ~ours:2. (0, 0, 2) (50, 200, 2) = 0.5
let%test "of ten that are half idle, as many as a quota lets us have" = idle ~ours:1. (0, 0, 10) (500, 1000, 10) = 1.

(* a container that has used up its quota has none, however idle the machine is *)
let idle_cpus w =
  let before = w.ticks and more = Sys_stubs.throttled () in
  let stopped = more > w.throttled in
  w.ticks <- Sys_stubs.cpu_ticks ();
  w.throttled <- more;
  if stopped then 0. else idle ~ours:(float_of_int (Lazy.force cpus)) before w.ticks

let room w = min (free ()) (int_of_float (idle_cpus w))

(* the only CPU of a small machine is never quite idle, for the one who asks was there *)
let crowded w = long_enough w && idle_cpus w < Float.min 1. (0.9 *. float_of_int (Lazy.force cpus))
