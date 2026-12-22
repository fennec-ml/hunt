type t = { mutable now : float; mutable sleepers : (float * int * unit Eio.Promise.u) list; mutable count : int }

let make ?(at = 0.) () = { now = at; sleepers = []; count = 0 }
let now t = t.now
let sleepers t = List.length t.sleepers

let sleep_until t due =
  if due > t.now then begin
    let woken, wake = Eio.Promise.create () in
    t.count <- t.count + 1;
    let id = t.count in
    t.sleepers <- (due, id, wake) :: t.sleepers |> List.sort (fun (a, i, _) (b, j, _) -> compare (a, i) (b, j));
    try Eio.Promise.await woken
    with e ->
      t.sleepers <- List.filter (fun (_, i, _) -> i <> id) t.sleepers;
      raise e
  end

let rec advance_to t target =
  match t.sleepers with
  | (due, _, wake) :: rest when due <= target ->
    t.now <- Float.max t.now due;
    t.sleepers <- rest;
    Eio.Promise.resolve wake ();
    (* let it run, hand its result to others, and perhaps sleep again before [target] *)
    let count = t.count in
    let rec turns n = Eio.Fiber.yield (); if n > 1 && t.count = count then turns (n - 1) in
    turns 8;
    advance_to t target
  | _ -> t.now <- Float.max t.now target

let advance t seconds = advance_to t (t.now +. seconds)

module Impl = struct
  type nonrec t = t
  type time = float

  let now = now
  let sleep_until = sleep_until
end

let handler = Eio.Time.Pi.clock (module Impl)
let eio t : float Eio.Time.clock_ty Eio.Resource.t = Eio.Resource.T (t, handler)

let%test_unit "sleepers wake in order, at their time, once it comes" =
  Ambient.run @@ fun _ ->
  let c = make ~at:100. () in
  let log = ref [] in
  let after s name = fun () -> Eio.Time.sleep (eio c) s; log := (name, now c) :: !log in
  Eio.Fiber.both
    (fun () -> Eio.Fiber.all [ after 20. "late"; after 5. "early"; (fun () -> after 5. "first" (); after 10. "second" ()) ])
    (fun () ->
      Eio.Fiber.yield ();
      advance c 4.;
      Hunt_unit.check_eq "nobody yet" ~expected:[] ~got:!log;
      advance c 100.);
  Hunt_unit.check_eq "all" ~expected:[ ("early", 105.); ("first", 105.); ("second", 115.); ("late", 120.) ] ~got:(List.rev !log);
  Hunt_unit.check_eq "and time went on" ~expected:204. ~got:(now c)
