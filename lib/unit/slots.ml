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

(* ── is the machine keeping up? ── *)

type watch = { mutable since : Budget_clock.reading }

let watch () = { since = Budget_clock.read () }

let waiting w =
  let now = Budget_clock.read () in
  if Budget_clock.ms w.since now < 50. then 0. (* a moment says nothing *)
  else begin
    let share = Budget_clock.waited_share w.since now in
    w.since <- now;
    share
  end
