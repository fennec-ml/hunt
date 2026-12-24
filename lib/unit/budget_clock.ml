(* A budget judges a test's OWN time: its wall clock without the time its threads waited, runnable, for a
   CPU other processes held (dune runs every library's tests at once). Never less than the CPU it used, never
   more than the wall clock; what it sleeps still counts. One that never slept has only its CPU time: whatever
   else went by was such a wait, also where the system does not say so, as for a container without a quota left.

   One sample is still noisy (a test moved to an efficiency core), so a passing test over its budget runs
   once more, ALONE, after the rest of its library, and its faster run counts: a slow test is slow twice. *)

type reading = { wall : int; cpu : int; pauses : int; waited : int }

let read () = let cpu, pauses = Sys_stubs.usage () in { wall = Sys_stubs.now_ns (); cpu; pauses; waited = Sys_stubs.runnable_ns () }

let wall_ns r = r.wall
let never = { wall = 0; cpu = 0; pauses = -1; waited = 0 }
let ms a b = float_of_int (b.wall - a.wall) /. 1e6
let cpu_ms a b = float_of_int (b.cpu - a.cpu) /. 1e6
let without_waits_ms a b = Float.min (ms a b) (Float.max (ms a b -. (float_of_int (b.waited - a.waited) /. 1e6)) (cpu_ms a b))
let own_ms a b = if a.pauses >= 0 && b.pauses = a.pauses then Float.min (ms a b) (cpu_ms a b) else without_waits_ms a b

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
