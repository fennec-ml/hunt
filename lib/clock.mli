(** A clock the test moves.

    Code that takes its clock as an argument can be tested through an hour of retries in no time:
    {[
      let clock = Hunt.Clock.make () in
      Eio.Fiber.both
        (fun () -> Mailer.run ~clock:(Hunt.Clock.eio clock) mailer)
        (fun () ->
          Hunt.Clock.advance clock 3600.;
          check "three attempts" (Mailer.attempts mailer = 3))
    ]} *)

type t

(** Starts [at] this time (default [0.]) and stands still. *)
val make : ?at:float -> unit -> t

val now : t -> float

(** Move on by this many seconds. Whoever sleeps until some time on the way wakes in order, at that time, and runs
    before the clock goes further. *)
val advance : t -> float -> unit

(** How many are asleep on it. *)
val sleepers : t -> int

(** As the clock Eio code expects. *)
val eio : t -> float Eio.Time.clock_ty Eio.Resource.t
