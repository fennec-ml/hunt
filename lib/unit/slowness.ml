(* A piece of work like a test's, which allocates, compares and walks, and what a computer of today needs for it. *)
let work () = ignore (Sys.opaque_identity (List.sort_uniq String.compare (List.init 1500 (fun i -> string_of_int (i * 7919 land 0xffff)))))
let usual_ms = 0.8

(* a run may know better: what it starts was built to be slow, say *)
let given () = match Option.bind (Env.get "HUNT_SLOWNESS") float_of_string_opt with Some f when f >= 1. -> Some f | _ -> None
let%fixture on_one n f = Hunt_unit.with_env [ ("HUNT_SLOWNESS", n) ] f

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
let%test "none is faster than usual" = on_one "0.5" glance >= 1. && on_one "much" glance >= 1.

(* Bytecode takes three times as long as native code for the work above and twenty times for arithmetic, so what is measured there says nothing of a test. *)
let interpreted = match Sys.backend_type with Bytecode -> 20. | Native | Other _ -> 1.

let of_any_test () = if given () = None then interpreted else 1.

(* As much work as the test did: where the system does not say how long a program waited for a CPU, only that waits as long. *)
let of_own_time ~cpu_ms = or_given (fun () -> interpreted *. Float.max 1. (measured Budget_clock.without_waits_ms (fun n from now -> n < 3 || (n < 100 && Budget_clock.cpu_ms from now < cpu_ms))))

(* Work without a pause, for only that shows what others leave of the CPU, and a container's quota of it: who works a little now
   and then is served at once. *)
let now ?between ?(during = 0.2) () =
  let until = ref (during *. 1000.) and sure = ref false in
  let more n from now =
    let ms = Budget_clock.ms from now in
    n < 3 || ms < !until
    (* one stall is much of a short look: if the machine seems slow, a longer one shows whether it is *)
    || ((not !sure) && ms >= 1.5 *. float_of_int n *. usual_ms && (sure := true; until := ms +. 200.; true))
  in
  let f = or_given (fun () -> measured Budget_clock.ms ?between more) in
  if f < 1.5 then 1. else f
let%test "what one is told is not measured" = on_one "20" (fun () -> [ now (); glance (); of_own_time ~cpu_ms:0. ]) = [ 20.; 20.; 20. ]
let%test "one stall does not decide: it looks on [budget 1s: for as long as that takes]" =
  let from = Hunt_unit.Moment.passed () and stalled = ref false in
  let stall () = if not !stalled then (stalled := true; Unix.sleepf 0.02) in
  ignore (on_one "" (fun () -> now ~during:0.001 ~between:stall ()));
  Hunt_unit.Moment.passed () -. from >= 0.22

let words f = if f < 1.5 then "" else Printf.sprintf " (this machine is %.0f times slower than usual)" f
let words_of_own_time f = if interpreted > 1. && given () = None then Printf.sprintf " (%.0f times as long as in native code, for this is bytecode)" f else words f
let%test "a machine as fast as usual, or nearly, is not mentioned" = words 1. = "" && words 1.4 = ""
let%test "a slow one is" = words 3.7 = " (this machine is 4 times slower than usual)"
let%test "bytecode has more time, unless one is told how much" =
  on_one "" (fun () -> of_own_time ~cpu_ms:0.) >= interpreted && on_one "2" (fun () -> of_own_time ~cpu_ms:0.) = 2. && on_one "2" (fun () -> words_of_own_time 2.) = words 2.
