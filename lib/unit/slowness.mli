(** How many times slower than a computer of today this machine is: 1, or more for a small board, an emulated one, a container with
    a tenth of a CPU, or one that has ten other things to do.

    Budgets and limits are in time of a computer of today, and here as many times longer. Nothing is measured before one of them
    is reached, so it costs a fast machine nothing, and holds for one that has become slow meanwhile. A limit of your own can do
    the same:
    {[ let ready_within s = took () <= s || took () <= s *. Slowness.now () ]}
    [HUNT_SLOWNESS=5] says it instead, for a program under test that was built to be slow. *)

(** By the clock on the wall, with all else the machine does: what someone who waits has to reckon with. It works for [during]
    seconds (default 0.2, and at least three pieces of work of a millisecond each), for 0.2 more if that seemed slow, and calls
    [between] after each piece. *)
val now : ?between:(unit -> unit) -> ?during:float -> unit -> float

(** What [HUNT_SLOWNESS] says. *)
val given : unit -> float option

(** The same for a test's own time ({!Budget}), after one that computed so long. In bytecode it is at least 20: arithmetic takes that much longer
    there, and a budget is about the code and not about how it was compiled. The native run of the same test keeps the budget as it is written. *)
val of_own_time : cpu_ms:float -> float

(** The speed of the CPU alone, a millisecond for each piece of work (default 3): the best of them counts. *)
val glance : ?pieces:int -> unit -> float

(** For the message of a budget or a limit: [" (this machine is 4 times slower than usual)"], or nothing where that is not so. *)
val words : float -> string

(** What each test has at least, before anything is measured: 20 in bytecode, else 1. *)
val of_any_test : unit -> float

(** The same as {!words}, for {!of_own_time}. *)
val words_of_own_time : float -> string
