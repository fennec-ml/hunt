(** The time a test may take. An inline test is a unit test, and a slow one is usually a naive one: each has [HUNT_BUDGET_MS]
    (default 50 ms) of its own time, and on a slow machine as much more as that is slower. One that needs more says so in its
    name, with the reason: ["parses the corpus \[budget 300ms: 200 real files\]"] (or [s], or [m]).

    It is for whoever writes the test. *)

val default_ms : float

(** Not on a CI machine, where [CI] is set, nor while opam builds a package: there no test is too slow, unless [HUNT_BUDGET_MS]
    asks for it. *)
val counts : bool

(** The budget a name carries, if any; an error when it is malformed. *)
val of_name : string -> (float option, string) result

(** After how many seconds a test is stopped (by [Alarm]). An inline test of a library on one's own machine has 30. One in a program of its
    own ([library] is [""]) has 300, for it may start servers and wait for processes, and so has every test where budgets do not count:
    of a CI machine nobody knows how slow it is. Each has a hundred times its budget (in milliseconds) where that is more. [given] goes
    for all of them, and is as much longer as a budget is over 300 ms. *)
val limit_s : ?given:float -> counts:bool -> library:string -> float -> float

(** What a test hears that ran for so many seconds, and had to be stopped: ["still running after 30 s"], more words about it, and how it
    gets more time. *)
val still_running : seconds:float -> string -> string
