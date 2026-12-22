(** A test's own time, on a machine other processes share. *)

type reading

val read : unit -> reading

(** Milliseconds between two readings that this process ran or slept, not waited for a CPU. *)
val own_ms : reading -> reading -> float

type lock

val with_lock : (lock -> 'a) -> 'a

(** Before a first sample: share the machine with every other first sample. True when it had to wait for the
    lock, which makes an earlier reading stale. *)
val first : lock -> bool

(** After one: pass the lock on, now and then. *)
val after_first : lock -> reading -> unit

(** A second sample, with no other sample running on the machine. *)
val alone : lock -> (unit -> 'a) -> 'a
