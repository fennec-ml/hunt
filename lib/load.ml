type t = { calls : int; errors : int; first_error : string option; seconds : float; per_second : float; p50 : float; p95 : float; p99 : float; slowest : float }

let percentile sorted q =
  match Array.length sorted with 0 -> 0. | n -> sorted.(max 0 (min (n - 1) (int_of_float (Float.ceil (q *. float n)) - 1)))

let summarize ~seconds ~errors ~first_error times =
  let sorted = Array.of_list times in
  Array.sort Float.compare sorted;
  let calls = Array.length sorted in
  { calls; errors; first_error; seconds; per_second = float calls /. Float.max seconds 1e-9; p50 = percentile sorted 0.5; p95 = percentile sorted 0.95;
    p99 = percentile sorted 0.99; slowest = percentile sorted 1. }

let run ?(clients = 10) ?calls ?seconds ?(client = fun work -> work ()) f =
  let calls = match calls, seconds with Some n, _ -> n | None, Some _ -> max_int | None, None -> 1000 in
  let started = Hunt_unit.Moment.passed () in
  let deadline = match seconds with Some s -> started +. s | None -> infinity in
  let left = ref calls and times = ref [] and errors = ref 0 and first_error = ref None in
  let rec work () =
    if !left > 0 && Hunt_unit.Moment.passed () < deadline then begin
      decr left;
      let t0 = Hunt_unit.Moment.passed () in
      (try f () with
       | Eio.Cancel.Cancelled _ as e -> raise e
       | e ->
         incr errors;
         if !first_error = None then first_error := Some (Hunt_unit.describe e));
      times := ((Hunt_unit.Moment.passed () -. t0) *. 1000.) :: !times;
      Eio.Fiber.yield ();
      work ()
    end
  in
  Ambient.run (fun _ -> Eio.Fiber.all (List.init (max 1 clients) (fun _ () -> client work)));
  summarize ~seconds:(Hunt_unit.Moment.passed () -. started) ~errors:!errors ~first_error:!first_error !times

let to_string t =
  Printf.sprintf "%d calls in %.2f s, %.0f per second; p50 %.2f ms, p95 %.2f ms, p99 %.2f ms, slowest %.2f ms%s" t.calls t.seconds t.per_second t.p50 t.p95
    t.p99 t.slowest (if t.errors = 0 then "" else Printf.sprintf "; %d failed" t.errors)

let expect ?p50 ?p95 ?p99 ?per_second ?(errors = 0) t =
  let broken slowness =
    let slow = Hunt_unit.Slowness.words slowness in
    let over name limit got = match limit with Some l when got > l *. slowness -> [ Printf.sprintf "%s is %.2f ms, over %.2f ms%s" name got l slow ] | _ -> [] in
    (if t.errors > errors then [ Printf.sprintf "%d calls failed, the first: %s" t.errors (Option.value t.first_error ~default:"") ] else [])
    @ over "p50" p50 t.p50 @ over "p95" p95 t.p95 @ over "p99" p99 t.p99
    @ match per_second with Some r when t.per_second *. slowness < r -> [ Printf.sprintf "%.0f per second, under %.0f%s" t.per_second r slow ] | _ -> []
  in
  if broken 1. <> [] then
    match broken (Limit.slowness ()) with [] -> () | l -> failwith (String.concat "\n" l ^ "\n" ^ to_string t)

let%test_unit "percentiles" =
  let t = summarize ~seconds:2. ~errors:0 ~first_error:None (List.init 100 (fun i -> float (100 - i))) in
  Hunt_unit.check_eq "of 1..100" ~expected:(50., 95., 99., 100., 50.) ~got:(t.p50, t.p95, t.p99, t.slowest, t.per_second);
  Hunt_unit.check "of nothing" ((summarize ~seconds:1. ~errors:0 ~first_error:None []).p99 = 0.)

let%fixture on_one n f = Hunt_unit.with_env [ ("HUNT_SLOWNESS", n) ] f

let%test "limits, wider on a slow machine" =
  let t = summarize ~seconds:1. ~errors:1 ~first_error:(Some "boom") [ 1.; 9. ] in
  expect ~errors:1 ~p50:2. ~per_second:2. t;
  on_one "3" (fun () -> expect ~errors:1 ~p99:5. ~per_second:5. t);
  match on_one "1" (fun () -> expect ~p99:5. t) with
  | () -> false
  | exception Failure m -> Hunt_unit.contains m "boom" && Hunt_unit.contains m "p99 is 9.00 ms, over 5.00 ms"
