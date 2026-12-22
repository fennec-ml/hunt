module Clock = Hunt.Clock

let in_eio f = Eio_main.run (fun _ -> f ())

let%test_unit "sleepers wake in order, each at its time" =
  in_eio @@ fun () ->
  let clock = Clock.make () and woke = ref [] in
  let time = Clock.eio clock in
  Eio.Switch.run @@ fun sw ->
  List.iter (fun s -> Eio.Fiber.fork ~sw (fun () -> Eio.Time.sleep time s; woke := (s, Clock.now clock) :: !woke)) [ 30.; 10.; 20.; 99. ];
  Clock.advance clock 50.;
  Hunt.Unit.check_eq "woke" ~expected:[ (10., 10.); (20., 20.); (30., 30.) ] ~got:(List.rev !woke);
  Hunt.Unit.check_eq "asleep" ~expected:1 ~got:(Clock.sleepers clock);
  Clock.advance clock 50.

let%test_unit "a sleeper that sleeps again on the way" =
  in_eio @@ fun () ->
  let clock = Clock.make () and ticks = ref 0 in
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.fork_daemon ~sw (fun () -> while true do Eio.Time.sleep (Clock.eio clock) 1.; incr ticks done; `Stop_daemon);
  Clock.advance clock 600.;
  Hunt.Unit.check_eq "ticks" ~expected:600 ~got:!ticks

let%test_unit "one that passes its result on before it sleeps again" =
  in_eio @@ fun () ->
  let clock = Clock.make () and seen = ref [] in
  let a = Eio.Stream.create 0 and b = Eio.Stream.create 0 in
  Eio.Switch.run @@ fun sw ->
  let forever f = Eio.Fiber.fork_daemon ~sw (fun () -> while true do f () done; `Stop_daemon) in
  forever (fun () -> Eio.Time.sleep (Clock.eio clock) 1.; Eio.Stream.add a (); Eio.Stream.take b);
  forever (fun () -> Eio.Stream.take a; seen := Clock.now clock :: !seen; Eio.Stream.add b ());
  Eio.Fiber.yield ();
  Clock.advance clock 3.;
  Hunt.Unit.check_eq "when" ~expected:[ 1.; 2.; 3. ] ~got:(List.rev !seen)
