(* A budget judges a test's OWN time: its wall clock without the time its threads waited, runnable, for a
   CPU other processes held (dune runs every library's tests at once). Never less than the CPU it used, never
   more than the wall clock; what it sleeps still counts.

   One sample is still noisy (a test moved to an efficiency core), so a passing test over its budget runs
   once more, ALONE, after the rest of its library, and its faster run counts: a slow test is slow twice. *)

type reading = { wall : int; cpu : int; waited : int }

let read () = { wall = Sys_stubs.now_ns (); cpu = Sys_stubs.cpu_ns (); waited = Sys_stubs.runnable_ns () }

let own_ms a b =
  let ms x y = float_of_int (y - x) /. 1e6 in
  let wall = ms a.wall b.wall in
  Float.min wall (Float.max (wall -. ms a.waited b.waited) (ms a.cpu b.cpu))

let ms a b = float_of_int (b.wall - a.wall) /. 1e6

let cpu_ms a b = float_of_int (b.cpu - a.cpu) /. 1e6

(* A piece of work like a test's, which allocates, compares and walks, and what a computer of today needs for it. *)
let work () = List.length (List.sort_uniq String.compare (List.init 1500 (fun i -> string_of_int (i * 7919 land 0xffff))))
let usual_ms = 0.8

let slowness () =
  let one _ = let from = read () in ignore (Sys.opaque_identity (work ())); own_ms from (read ()) in
  Float.max 1. (List.fold_left Float.min infinity (List.init 3 one) /. usual_ms)

let waited_share a b =
  let waited = b.waited - a.waited and ran = b.cpu - a.cpu in
  if waited <= 0 then 0. else float_of_int waited /. float_of_int (waited + ran)

(* Every runner of a build shares one lock file. First samples hold it shared; a second sample holds it
   exclusively. Byte 0 is the door: a second sample closes it before it waits for the running tests to end, so
   a stream of new first samples cannot starve it.

   Taking the lock costs three system calls, more than most tests, so a first sample keeps it for as long as
   [hold_ns] and passes it on to the next test. *)
type lock = { fd : int; mutable since : int (* when the shared lock was taken; 0 = not held *) }

let hold_ns = 5_000_000
let unlock = 0 and exclusive = 1 and shared = 2

let release l = if l.since <> 0 then (Sys_stubs.lock l.fd unlock 0; l.since <- 0)

let first l =
  if l.fd >= 0 && l.since = 0 then begin
    Sys_stubs.lock l.fd shared 0;
    Sys_stubs.lock l.fd unlock 1;
    l.since <- Sys_stubs.now_ns ();
    true
  end
  else false

let after_first l (now : reading) = if l.fd >= 0 && now.wall - l.since > hold_ns then release l

let alone l f =
  release l;
  if l.fd < 0 then f ()
  else begin
    Sys_stubs.lock l.fd exclusive 1;
    Sys_stubs.lock l.fd exclusive 0;
    Fun.protect ~finally:(fun () -> Sys_stubs.lock l.fd unlock 0) f
  end

(* no lock outside a build, nor for a lone runner that says so (a warm worker) *)
let with_lock f =
  let fd =
    match Build.root () with
    | Some root when Env.get "HUNT_TIMING_LOCK" <> Some "off" -> Sys_stubs.lock_open (root ^ "/.hunt-timing")
    | _ -> -1
  in
  let l = { fd; since = 0 } in
  Fun.protect ~finally:(fun () -> if fd >= 0 then (release l; Sys_stubs.lock_close fd)) (fun () -> f l)
