(* Tests that never end, each in another way, and what a run says of them. They have a fifth of a second. *)

let rec compute n : bool = compute (n + 1)
let rec for_ever () : bool = Unix.sleepf 1.; for_ever ()

let%test "one that ends" = true
let%test "one that computes" = compute 0
let%test "one that waits, again and again" = for_ever ()
let%test "one that waits" = Unix.select [] [] [] (-1.) = ([], [], [])
let%test "one that catches whatever comes" = try for_ever () with _ -> true
let%test "Eio" = Eio_main.run (fun _ -> Eio.Promise.await (fst (Eio.Promise.create ())))
let%test "another domain" = Domain.join (Domain.spawn (fun () -> compute 0))
let%test "another thread" =
  Thread.set_uncaught_exception_handler ignore;
  Thread.join (Thread.create compute 0);
  true

(* the exception is for the test, else the other thread would never hear that it is over *)
let%test "one that computes beside another thread" =
  let goes_on = Atomic.make true in
  let other = Thread.create (fun () -> while Atomic.get goes_on do Thread.yield () done) () in
  Fun.protect ~finally:(fun () -> Atomic.set goes_on false; Thread.join other) (fun () -> compute 0)

let%prop "a property" = fun (b : bool) -> (not b) || for_ever ()
let%golden "a golden" = if for_ever () then "never" else "" [@@is {|once|}]
let%test "another that ends" = true
let () = Hunt_unit.main ()
