(* What a test says when it fails. *)

exception Check_failed of string

let fail message = raise (Check_failed message)
let check what cond = if not cond then fail ("check failed: " ^ what)

let differ ?show expected got =
  if Show.is_string expected && Show.is_string got then Diff.strings ~expected:(Obj.magic expected : string) ~got:(Obj.magic got : string)
  else
    let show = Option.value show ~default:Show.value in
    Diff.strings ~expected:(show expected) ~got:(show got)

let check_eq ?show ?(equal = ( = )) what ~expected ~got = if not (equal expected got) then fail (what ^ "\n" ^ differ ?show expected got)

let check_raises what expected f =
  match f () with
  | _ -> fail (what ^ ": nothing was raised")
  | exception e when expected e -> ()
  | exception e -> fail (Printf.sprintf "%s: raised %s" what (Printexc.to_string e))

let raised f = match f () with _ -> None | exception e -> Some e

exception Skipped of string

let skip why = raise (Skipped why)

exception Endless of string

let median l = List.nth (List.sort compare l) (List.length l / 2)

let median_ms ?(runs = 9) f =
  ignore (Sys.opaque_identity (f ()));
  (* its own time, as a budget has it: without the wait for a CPU that others had *)
  let run _ = let from = Budget_clock.read () in ignore (Sys.opaque_identity (f ())); Budget_clock.own_ms from (Budget_clock.read ()) in
  (* and as on a computer of today. This one may become slower on the way, so three looks at it: before, half way and after *)
  let look () = Slowness.glance ~pieces:1 () in
  let before = look () in
  let some = List.init (runs / 2) run in
  let half_way = look () in
  let others = List.init (runs - (runs / 2)) run in
  median (some @ others) /. median [ before; half_way; look () ]
(* the time of the CPU, for it is the same on every machine *)
let%fixture compute ms = let until = Sys.time () +. (ms /. 1000.) in while Sys.time () < until do () done
let%test "median_ms is of a computer of today" = Hunt_unit.with_env [ ("HUNT_SLOWNESS", "10") ] (fun () -> median_ms ~runs:3 (fun () -> compute 5.)) < 2.
let%test "and of what a function sleeps too [budget 1s: it sleeps]" = Hunt_unit.with_env [ ("HUNT_SLOWNESS", "1") ] (fun () -> median_ms ~runs:3 (fun () -> Unix.sleepf 0.005)) >= 4.

let allocated f =
  ignore (Sys.opaque_identity (f ()));
  let words () = let minor, promoted, major = Gc.counters () in minor +. major -. promoted in
  let none = let from = words () in words () -. from in
  let from = words () in
  ignore (Sys.opaque_identity (f ()));
  int_of_float (words () -. from -. none)
let%test "words allocated" = allocated (fun () -> ()) = 0 && allocated (fun () -> List.init 10 Fun.id) >= 30 && allocated (fun () -> Bytes.create 100_000) > 10_000

let describe = function
  | Check_failed m | Failure m | Endless m -> m
  | Golden.Mismatch { expected; got; how } -> Golden.explain ~expected ~got ~how
  | e -> (
    let what = Printexc.to_string e in
    match Printexc.get_backtrace () with "" -> what | trace -> what ^ "\n" ^ String.trim trace)
