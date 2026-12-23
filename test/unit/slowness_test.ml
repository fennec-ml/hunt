open Hunt_unit

let on_one n f = with_env [ ("HUNT_SLOWNESS", n) ] f

let%test "a machine as fast as usual, or nearly, is not mentioned" = Slowness.words 1. = "" && Slowness.words 1.4 = ""
let%test "a slow one is" = Slowness.words 3.7 = " (this machine is 4 times slower than usual)"
let%test "what one is told is not measured" = on_one "20" (fun () -> [ Slowness.now (); Slowness.glance (); Slowness.of_own_time ~cpu_ms:0. ]) = [ 20.; 20.; 20. ]
let%test "none is faster than usual" = on_one "0.5" Slowness.glance >= 1. && on_one "much" Slowness.glance >= 1.

(* the time of the CPU, for it is the same on every machine *)
let compute ms = let until = Sys.time () +. (ms /. 1000.) in while Sys.time () < until do () done

let%test "median_ms is of a computer of today" = on_one "10" (fun () -> median_ms ~runs:3 (fun () -> compute 5.)) < 2.
let%test "and of what a function sleeps too [budget 1s: it sleeps]" = on_one "1" (fun () -> median_ms ~runs:3 (fun () -> Unix.sleepf 0.005)) >= 4.

let%test "one stall does not decide: it looks on [budget 1s: for as long as that takes]" =
  let from = Moment.passed () and stalled = ref false in
  let stall () = if not !stalled then (stalled := true; Unix.sleepf 0.02) in
  ignore (on_one "" (fun () -> Slowness.now ~during:0.001 ~between:stall ()));
  Moment.passed () -. from >= 0.22
