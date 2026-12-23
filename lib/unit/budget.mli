(** The time a test may take. An inline test is a unit test, and a slow one is usually a naive one: each has [HUNT_BUDGET_MS]
    (default 50 ms) of its own time, and on a slow machine as much more as that is slower. One that needs more says so in its
    name, with the reason: ["parses the corpus \[budget 300ms: 200 real files\]"] (or [s], or [m]). *)

val default_ms : float

(** The budget a name carries, if any; an error when it is malformed. *)
val of_name : string -> (float option, string) result
