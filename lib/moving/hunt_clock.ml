external real_ns : unit -> int = "hunt_clock_real_ns"
external move : int -> unit = "hunt_move_clock"
external moved : unit -> int = "hunt_clock_moved_by"
external can_move : unit -> bool = "hunt_clock_can_move"

let () = Hunt_unit.Moment.clock := Some { real_ns; move; moved; can_move = can_move () }

(* between two lines of a program any time may pass, so a clock is right if it is later by no more than a clock that nothing moves *)
let%test "another day, and back" =
  let open Hunt_unit in
  let open Moment in
  let from = passed () in
  let today = Unix.gettimeofday () in
  let is day now = now >= day && now -. day <= passed () -. from +. 0.1 in
  let may, nineties, again = at_time "2031-05-01T09:00" (fun () -> let may = Unix.time () in let nineties = at_time "1999-01-01" Unix.time in (may, nineties, Unix.time ())) in
  is (time "2031-05-01T09:00") may && is (time "1999-01-01") nineties && is (time "2031-05-01T09:00") again
  && is today (Unix.gettimeofday ()) && raised (fun () -> at_time "1999-01-01" (fun () -> raise Exit)) = Some Exit
let%test "a sleep is as long as ever [budget 1s: it sleeps]" =
  let open Hunt_unit in
  let open Moment in
  let from = passed () in
  let slept = at_time "1999-01-01" (fun () -> let from = Unix.gettimeofday () in Unix.sleepf 0.02; Unix.gettimeofday () -. from) in
  slept >= 0.019 && slept <= passed () -. from +. 0.001
