(** The event loop the running tests share, so that a test needs no environment passed to it. *)

(** Run with the loop: the one already running, or a new one. *)
val run : (Eio_unix.Stdenv.base -> 'a) -> 'a

(** Use a loop someone else started. *)
val within : Eio_unix.Stdenv.base -> (unit -> 'a) -> 'a

(** Wait, letting other tests go on. *)
val sleep : float -> unit

(** Let other tests go on, without a wait. *)
val yield : unit -> unit

(** Go through with it although the test was given up, to clean up after it. *)
val protect : (unit -> 'a) -> 'a

(** A loopback port that nothing uses at the moment, that no connection will be given, and that no other test of the build got. *)
val free_port : unit -> int

(** Whether a server could have this port now. *)
val is_free : int -> bool

(** Skips the test if this needs a port or a terminal and opam is building in a sandbox without them. *)
val unless_opam_forbids : (unit -> 'a) -> 'a

(** Whether something listens on this loopback port. *)
val port_open : int -> bool
