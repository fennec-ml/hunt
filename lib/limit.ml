open Hunt_unit

type look = { at : float; during : float; slowness : float }

let last = ref { at = neg_infinity; during = 0.; slowness = 1. } and looking = ref false

(* Many that look at once would take each other for a slow machine. So one looks, and what it saw holds for a second. *)
let rec slowness ?(during = 0.2) () =
  match Slowness.given () with
  | Some f -> f
  | None when !last.during >= during && Moment.passed () -. !last.at < 1. -> !last.slowness
  | None when !looking -> Ambient.sleep 0.01; slowness ~during ()
  | None ->
    looking := true;
    Fun.protect ~finally:(fun () -> looking := false) @@ fun () ->
    let slowness = Slowness.now ~during ~between:Ambient.yield () in
    last := { at = Moment.passed (); during; slowness };
    slowness

type t = {
  seconds : float;
  mutable until : float;
  mutable ask : float;
  mutable slowness : float;  (* what it has been given time for so far *)
  mutable stops : int;
}

(* A test that hangs says so within the hour, however slow the machine is. *)
let most = 3600.

let start seconds =
  let from = Moment.passed () in
  { seconds; until = from +. seconds; ask = (if seconds > 0. then from +. (seconds /. 2.) else infinity); slowness = 1.; stops = 0 }

let left t = Float.max 0. (t.until -. Moment.passed ())
let words t = Slowness.words t.slowness

(* The machine is asked at half time and at the end: so what is given up had half of its time, at least, on one that is as fast as
   it was told. And once more after each time it got more. *)
let ask_the_machine t =
  let slowness = slowness ~during:(Float.min 0.2 (t.seconds /. 10.)) () and at_the_end = t.ask >= t.until in
  let slower = slowness > 1.2 *. t.slowness in
  if slower then begin
    let long f = Float.min (f *. t.seconds) (Float.max most t.seconds) in
    t.until <- t.until +. long slowness -. long t.slowness;
    t.slowness <- slowness
  end;
  t.ask <- (if at_the_end && not slower then infinity else t.until)

(* never right after it was asked, for that took a moment: there is a last look at what one waits for *)
let over t = if Moment.passed () >= t.ask then (ask_the_machine t; false) else Moment.passed () >= t.until

(* What passed in a machine that slept, or in a program that was stopped, is not counted: nothing could happen in it. One that is
   late again and again is slow, and has its time for that. *)
let late t s =
  if s > 1. && t.stops < 5 then begin
    t.stops <- t.stops + 1;
    t.until <- t.until +. s;
    t.ask <- t.ask +. s
  end

let rest t s =
  let from = Moment.passed () in
  Ambient.sleep s;
  late t (Moment.passed () -. from -. s)

let before t f =
  let rec run_out () = if over t then Error (words t) else (rest t (Float.min 0.25 (left t)); run_out ()) in
  let done_ a b = match a with Ok _ -> a | Error _ -> b in
  Eio.Fiber.first ~combine:done_ (fun () -> Ok (f ())) run_out

let beside t f =
  let rec watch () = rest t 0.25; watch () in
  Eio.Fiber.first f watch

let within seconds f = before (start seconds) f

let until seconds look =
  let t = start seconds in
  let rec go pause =
    match look () with
    | Some v -> Ok v
    | None -> if over t then Error (words t) else (rest t pause; go (Float.min 0.05 (pause *. 1.5)))
  in
  go 0.002

let eventually ?within:(seconds = 5.) ?(interval = 0.05) f =
  let t = start seconds in
  let rec go () =
    match f () with
    | v -> v
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception _ when not (over t) -> rest t interval; go ()
    | exception ((Failure _ | Check_failed _) as e) -> failwith (Printf.sprintf "still not so after %.1f s%s: %s" seconds (words t) (describe e))
  in
  go ()

let%test "eventually returns once it holds" =
  let tries = ref 0 in
  eventually ~interval:0. (fun () -> incr tries; if !tries < 3 then failwith "not yet" else !tries) = 3

let%test "eventually gives up with the last reason" =
  match eventually ~within:0. (fun () -> failwith "no mail") with () -> false | exception Failure m -> contains m "no mail"

let%fixture on_one n f = with_env [ ("HUNT_SLOWNESS", n) ] f
let%fixture timed f = let from = Moment.passed () in let r = f () in (r, Moment.passed () -. from)

let%test "a slow machine has as much more time, and the message says why [budget 1s: it sleeps]" =
  let r, took = timed (fun () -> on_one "4" (fun () -> until 0.005 (fun () -> None))) in
  r = Error " (this machine is 4 times slower than usual)" && took >= 0.02

let%test "no time at all is none on a slow one either" = on_one "1000" (fun () -> until 0. (fun () -> None)) = Error ""

(* each a little later than the one before *)
let%fixture asked t = List.map (fun n -> Ambient.sleep 0.002; on_one n (fun () -> over t))

let%test "asked at half time and at the end, and then there is a last look [budget 1s: it sleeps]" =
  asked (start 0.001) [ "1"; "1"; "1"; "1" ] = [ false; false; true; true ]

let%test "a machine that became slow on the way [budget 1s: it sleeps]" =
  let t = start 0.001 in
  asked t [ "1"; "5"; "5"; "5" ] = [ false; false; false; true ] && words t = " (this machine is 5 times slower than usual)"

let%test "a stop does not count, but it ends all the same" =
  let t = start 5. in
  late t 100.;
  let once = left t in
  List.iter (late t) (List.init 100 (fun _ -> 100.));
  once > 100. && left t < 1000.

let%test "it is noticed beside what keeps the time itself [budget 2s: it stands still for a second]" =
  let t = start 5. in
  Ambient.run (fun _ -> beside t (fun () -> Ambient.sleep 0.001; Unix.sleepf 1.3; Ambient.sleep 0.001));
  t.stops = 1

let%test "one that is fast again [budget 1s: it sleeps]" = asked (start 0.001) [ "3"; "1"; "1"; "1" ] = [ false; false; true; true ]
