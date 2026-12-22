(** How much to do at once, on a machine that others use too.

    dune starts many runners at a time and none knows of the others. So whatever a runner wants to do beside its first thing
    takes a slot, one of as many as there are CPUs in the whole build; and it watches how long it waits for a CPU, which
    tells of everything else the machine is doing. *)

type t

(** A free slot, if there is one. *)
val take : unit -> t option

val give : t -> unit

(** How many are free. *)
val free : unit -> int

type watch

val watch : unit -> watch

(** The part of the time since the last question that this process was ready to run and had no CPU: 0 is an idle machine.
    Always 0 where the system does not say. *)
val waiting : watch -> float
