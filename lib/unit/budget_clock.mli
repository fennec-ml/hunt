(** A test's own time, on a machine other processes share. *)

type reading

val read : unit -> reading
val never : reading

(** Milliseconds between two readings that this process ran or slept, not waited for a CPU. *)
val own_ms : reading -> reading -> float

(** The same, but with those waits of which the system says nothing. *)
val without_waits_ms : reading -> reading -> float

(** Milliseconds on the wall between two readings. *)
val ms : reading -> reading -> float

(** When it was taken, by a clock that nothing moves. *)
val wall_ns : reading -> int

(** Milliseconds of CPU used between two readings. *)
val cpu_ms : reading -> reading -> float

(** Of the time between them that it wanted a CPU, the part it had to wait for one. *)
val waited_share : reading -> reading -> float

type lock

val with_lock : (lock -> 'a) -> 'a

(** Before a first sample: share the machine with every other first sample. True when it had to wait for the
    lock, which makes an earlier reading stale. *)
val first : lock -> bool

(** After one: pass the lock on, now and then. *)
val after_first : lock -> reading -> unit

(** A second sample, with no other sample running on the machine. *)
val alone : lock -> (unit -> 'a) -> 'a
