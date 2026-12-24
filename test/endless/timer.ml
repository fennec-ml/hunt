(* The one timer that does for all tests: here each has three seconds, and what is left of them when a test looks is no less, however
   long the tests before it took. So no test ever hears of a signal that is not for it. *)

let left () = Unix.(getitimer ITIMER_REAL).it_value

let before = ref (Hunt_unit.Moment.passed ())
let at_least_three () =
  let since_then = Hunt_unit.Moment.passed () -. !before in
  let left = left () in
  Hunt_unit.check (Printf.sprintf "%.3f s left, %.3f s after the test before" left since_then) (left +. since_then >= 3. && left <= 3.2)

let () =
  for i = 1 to 10 do
    Hunt_unit.test_unit (Printf.sprintf "one of many %d" i) (fun () -> at_least_three (); before := Hunt_unit.Moment.passed (); Unix.sleepf 0.03)
  done

let%test_unit "one that has a use for the timer itself" =
  let rang = ref false in
  let old = Sys.signal Sys.sigalrm (Signal_handle (fun _ -> rang := true)) in
  ignore (Unix.(setitimer ITIMER_REAL { it_interval = 0.; it_value = 0.001 }) : Unix.interval_timer_status);
  while not !rang do Unix.sleepf 0.001 done;
  Sys.set_signal Sys.sigalrm old;
  Unix.sleepf 0.12;
  before := Hunt_unit.Moment.passed ()

let%test_unit "and the next has it again" = at_least_three ()
let%test "with more time where the budget is more [budget 3s: ten times 300 ms]" = left () > 29.

let () =
  let code = Hunt_unit.run () in
  assert (left () = 0. && Sys.signal Sys.sigalrm Signal_default = Signal_default);
  exit code
