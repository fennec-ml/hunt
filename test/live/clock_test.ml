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
  Clock.advance clock 3600.;
  Hunt.Unit.check_eq "ticks" ~expected:3600 ~got:!ticks
