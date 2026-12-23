(** How many times slower than a computer of today this machine is: 1, or more for a small board, an emulated one, a container with
    a tenth of a CPU, or one that has ten other things to do.

    Budgets and limits are in time of a computer of today, and here as many times longer. Nothing is measured before one of them
    is reached, so it costs a fast machine nothing, and holds for one that has become slow meanwhile. A limit of your own can do
    the same:
    {[ let ready_within s = took () <= s || took () <= s *. Slowness.now () ]}
    [HUNT_SLOWNESS=5] says it instead, for a program under test that was built to be slow. *)

(** Beside a clock on the wall, with all else the machine does: what someone who waits has to reckon with. Takes ten milliseconds,
    and on a slow machine at most three times what it needs for one. It calls [between] now and then. *)
val now : ?between:(unit -> unit) -> unit -> float

(** The same for a test's own time ({!Budget}), after one that computed so long. *)
val of_own_time : cpu_ms:float -> float

(** The speed of the CPU alone, a millisecond for each piece of work (default 3): the best of them counts. *)
val glance : ?pieces:int -> unit -> float

(** For the message of a budget or a limit: [" (this machine is 4 times slower than usual)"], or nothing where that is not so. *)
val words : float -> string
