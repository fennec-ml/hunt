let fail s = invalid_arg (Printf.sprintf "%S is not a time; write it like 2026-12-15, 2026-12-15T09:30 or 2026-12-15T09:30:00+01:00" s)

(* days since 1970-01-01, by the calendar we have had since 1582 *)
let days y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - (era * 400) in
  let doy = (((153 * (m + if m > 2 then -3 else 9)) + 2) / 5) + d - 1 in
  (era * 146097) + (yoe * 365) + (yoe / 4) - (yoe / 100) + doy - 719468

let last_day y m = match m with 2 -> if (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0 then 29 else 28 | 4 | 6 | 9 | 11 -> 30 | _ -> 31

let time s =
  let n = String.length s in
  let bad () = fail s in
  let digits i k =
    if i + k > n then bad ();
    let v = ref 0 in
    for j = i to i + k - 1 do match s.[j] with '0' .. '9' as c -> v := (!v * 10) + Char.code c - 48 | _ -> bad () done;
    !v
  in
  let is i c = i < n && s.[i] = c in
  let within lo hi v = if v < lo || v > hi then bad () else v in
  let y = digits 0 4 in
  if not (is 4 '-' && is 7 '-') then bad ();
  let m = within 1 12 (digits 5 2) in
  let d = within 1 (last_day y m) (digits 8 2) in
  let day = float_of_int (days y m d * 86400) in
  if n = 10 then day
  else begin
    if not (is 10 'T' || is 10 ' ') then bad ();
    let h = within 0 23 (digits 11 2) in
    if not (is 13 ':') then bad ();
    let min = within 0 59 (digits 14 2) in
    let sec, i = if is 16 ':' then (within 0 59 (digits 17 2), 19) else (0, 16) in
    let rec fraction i scale acc = match if i < n then s.[i] else ' ' with '0' .. '9' as c -> fraction (i + 1) (scale /. 10.) (acc +. (float_of_int (Char.code c - 48) *. scale)) | _ -> (acc, i) in
    let part, i = if is i '.' then fraction (i + 1) 0.1 0. else (0., i) in
    let zone =
      if i = n || (is i 'Z' && i + 1 = n) then 0
      else if (is i '+' || is i '-') && is (i + 3) ':' && i + 6 = n then
        (if is i '+' then 1 else -1) * ((within 0 23 (digits (i + 1) 2) * 60) + within 0 59 (digits (i + 4) 2))
      else bad ()
    in
    day +. float_of_int (((h * 60) + min - zone) * 60 + sec) +. part
  end
let%test "times" =
  List.for_all (fun (s, t) -> time s = t)
    [ ("1970-01-01", 0.); ("2026-12-15", 1797292800.); ("2024-02-29T12:00Z", 1709208000.); ("2026-12-15T09:30:05.25", 1797327005.25); ("2026-12-15 09:30+01:00", 1797323400.);
      ("1969-12-31T23:59:59Z", -1.); ("2000-03-01", 951868800.) ]
let%test "what is no time" =
  List.for_all (fun s -> match time s with _ -> false | exception Invalid_argument m -> Hunt_unit.contains m "2026-12-15T09:30")
    [ ""; "today"; "2026-02-29"; "2026-13-01"; "2026-12-15T25:00"; "2026-12-15T09:30x"; "2026-12-15T09"; "15.12.2026" ]

let passed () = float_of_int (Sys_stubs.now_ns ()) *. 1e-9

(* ── being there ── *)

let real_ns = Sys_stubs.real_ns
let offset_to t = int_of_float (t *. 1e6) * 1000 - real_ns ()

let from_environment = lazy (Option.map time (Env.get "HUNT_NOW"))

let at_time when_ f =
  let offset = offset_to (time when_) in
  if not (Sys_stubs.clock_can_move ()) then
    failwith "at_time: this program runs under ocamlrun with its C code in libraries, and asks a clock hunt cannot move; a native one, or a self-contained one, does not";
  let before = Sys_stubs.clock_moved () in
  Sys_stubs.clock_move offset;
  Fun.protect ~finally:(fun () -> Sys_stubs.clock_move before) f
(* between two lines of a program any time may pass, so a clock is right if it is later by no more than a clock that nothing moves *)
let%test "another day, and back" =
  let from = passed () in
  let today = Unix.gettimeofday () in
  let is day now = now >= day && now -. day <= passed () -. from +. 0.1 in
  let may, nineties, again = at_time "2031-05-01T09:00" (fun () -> let may = Unix.time () in let nineties = at_time "1999-01-01" Unix.time in (may, nineties, Unix.time ())) in
  is (time "2031-05-01T09:00") may && is (time "1999-01-01") nineties && is (time "2031-05-01T09:00") again
  && is today (Unix.gettimeofday ()) && Hunt_unit.raised (fun () -> at_time "1999-01-01" (fun () -> raise Exit)) = Some Exit
let%test "a sleep is as long as ever [budget 1s: it sleeps]" =
  let from = passed () in
  let slept = at_time "1999-01-01" (fun () -> let from = Unix.gettimeofday () in Unix.sleepf 0.02; Unix.gettimeofday () -. from) in
  slept >= 0.019 && slept <= passed () -. from +. 0.001

let start () = Option.iter (fun t -> if Sys_stubs.clock_can_move () then Sys_stubs.clock_move (offset_to t)) (Lazy.force from_environment)
