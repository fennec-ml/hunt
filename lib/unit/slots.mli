(** How much to do at once, on a machine that others use too.

    dune starts many runners at a time, and none knows of the others. So whatever a runner does beside its first thing takes a
    slot, one of as many as the machine has CPUs, in the whole build. What else the machine is doing shows in how many of its
    CPUs are idle: of those that this program may use, if it is in a container. *)

type t

(** A free slot, if there is one. *)
val take : unit -> t option

val give : t -> unit

(** Whether this port is for you: you have not asked for it before, nor has another runner of the build that still runs. *)
val port : int -> bool

(** How many CPUs were idle between two looks at their clock ticks (idle, all, of how many CPUs), and no more than [ours]: a quota
    may let us have fewer. *)
val idle : ours:float -> int * int * int -> int * int * int -> float

type watch

val watch : unit -> watch

(** For how many more there is room: free slots, but no more than CPUs were idle since the last question. *)
val room : watch -> int

(** Of the time since the last question that this process wanted a CPU, the part it had to wait for one. It says something of
    a process that computes; one that mostly waits for others is always kept waiting a little. *)
val waiting : watch -> float

(** Whether, since the last question, not one CPU was idle on average. The only CPU of a machine counts as idle when nobody but
    you had some of it. *)
val crowded : watch -> bool
