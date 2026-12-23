(* A piece of work like a test's, which allocates, compares and walks, and what a computer of today needs for it. *)
let work () = ignore (Sys.opaque_identity (List.sort_uniq String.compare (List.init 1500 (fun i -> string_of_int (i * 7919 land 0xffff)))))
let usual_ms = 0.8

(* a run may know better: what it starts was built to be slow, say *)
let given () = match Option.bind (Env.get "HUNT_SLOWNESS") float_of_string_opt with Some f when f >= 1. -> Some f | _ -> None

(* how much longer than usual the work takes by this clock, piece after piece while [more] says so *)
let measured clock ?(between = ignore) more =
  let from = Budget_clock.read () in
  let rec go pieces =
    work ();
    between ();
    let now = Budget_clock.read () in
    if more pieces from now then go (pieces + 1) else clock from now /. (float_of_int pieces *. usual_ms)
  in
  go 1

let or_given f = match given () with Some f -> f | None -> Float.max 1. (f ())

let glance ?(pieces = 3) () = or_given (fun () -> List.fold_left Float.min infinity (List.init pieces (fun _ -> measured Budget_clock.own_ms (fun _ _ _ -> false))))

(* As much work as the test did: where the system does not say how long a program waited for a CPU, only that waits as long. *)
let of_own_time ~cpu_ms = or_given (fun () -> measured Budget_clock.without_waits_ms (fun n from now -> n < 3 || (n < 100 && Budget_clock.cpu_ms from now < cpu_ms)))

(* Work without a pause, for only that shows what others leave of the CPU, and a container's quota of it: who works a little now
   and then is served at once. *)
let now ?between ?(during = 0.2) () =
  let f = or_given (fun () -> measured Budget_clock.ms ?between (fun n from now -> n < 3 || Budget_clock.ms from now < during *. 1000.)) in
  if f < 1.5 then 1. else f

let words f = if f < 1.5 then "" else Printf.sprintf " (this machine is %.0f times slower than usual)" f
