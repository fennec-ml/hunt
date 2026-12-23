(* what a test has around it *)
open Hunt_unit

let%test "times" =
  List.for_all (fun (s, t) -> time s = t)
    [ ("1970-01-01", 0.); ("2026-12-15", 1797292800.); ("2024-02-29T12:00Z", 1709208000.); ("2026-12-15T09:30:05.25", 1797327005.25); ("2026-12-15 09:30+01:00", 1797323400.);
      ("1969-12-31T23:59:59Z", -1.); ("2000-03-01", 951868800.) ]

let%test "what is no time" =
  List.for_all (fun s -> match time s with _ -> false | exception Invalid_argument m -> contains m "2026-12-15T09:30")
    [ ""; "today"; "2026-02-29"; "2026-13-01"; "2026-12-15T25:00"; "2026-12-15T09:30x"; "2026-12-15T09"; "15.12.2026" ]

(* between two lines of a program any time may pass, so a clock is right if it is later by no more than a clock that nothing moves *)
let%test "another day, and back" =
  let from = Moment.passed () in
  let today = Unix.gettimeofday () in
  let is day now = now >= day && now -. day <= Moment.passed () -. from +. 0.1 in
  let may, nineties, again = at_time "2031-05-01T09:00" (fun () -> let may = Unix.time () in let nineties = at_time "1999-01-01" Unix.time in (may, nineties, Unix.time ())) in
  is (time "2031-05-01T09:00") may && is (time "1999-01-01") nineties && is (time "2031-05-01T09:00") again
  && is today (Unix.gettimeofday ()) && raised (fun () -> at_time "1999-01-01" (fun () -> raise Exit)) = Some Exit

let%test "a sleep is as long as ever [budget 1s: it sleeps]" =
  let from = Moment.passed () in
  let slept = at_time "1999-01-01" (fun () -> let from = Unix.gettimeofday () in Unix.sleepf 0.02; Unix.gettimeofday () -. from) in
  slept >= 0.019 && slept <= Moment.passed () -. from +. 0.001

let%test "tests run in UTC" = (Unix.localtime 0.).tm_hour = 0 && with_env [ ("TZ", "UTC-2") ] (fun () -> (Unix.localtime 0.).tm_hour) = 2 && (Unix.localtime 0.).tm_hour = 0

let%test "variables, and as they were" =
  let seen () = (Sys.getenv_opt "HUNT_A", Sys.getenv_opt "HOME" <> None) in
  let before = seen () in
  with_env [ ("HUNT_A", "1"); ("HOME", "") ] seen = (Some "1", false) && seen () = before && before = (None, true)

let%test "what is printed, errors too" =
  let speak () = print_string "a"; prerr_string "b"; Printf.printf "c"; Format.eprintf "d" in
  printed ~errors:true speak |> String.length = 4 && printed (fun () -> print_string "a"; Format.printf "@[c@]") = "ac"

let%test "a rule about the source" =
  let rows = lines_with "let%test \"a rule about" (files ~ending:"_test.ml" ".") in
  List.length rows = 1 && String.starts_with ~prefix:"./around_test.ml:" (List.hd rows) && match files "nowhere" with _ -> false | exception Check_failed m -> contains m "source_tree nowhere"

let%test "words allocated" = allocated (fun () -> ()) = 0 && allocated (fun () -> List.init 10 Fun.id) >= 30 && allocated (fun () -> Bytes.create 100_000) > 10_000
