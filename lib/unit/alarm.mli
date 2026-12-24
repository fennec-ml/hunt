(** A test that does not end is stopped, fails with the place it was at, and the others go on.

    It has so much longer than it may take ({!Budget.limit_s}) that a slow machine never sees this. [HUNT_LIMIT_S=5] gives another number
    of seconds, [0] none, for a debugger say. *)

(** Keep the time for the tests that {!attempt} runs in here. *)
val during : (unit -> 'a) -> 'a

(** Run the body of a test that began then. One that had to be stopped fails with {!Check.Endless}. *)
val attempt : Registry.case -> since:Budget_clock.reading -> (unit -> unit) -> (unit, exn) result

(** What there is to say of the test that is running, once it had to be stopped; else [""]. *)
val said : unit -> string
