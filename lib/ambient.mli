(** The event loop the running tests share, so that a test needs no environment passed to it. *)

(** Run with the loop: the one already running, or a new one. *)
val run : (Eio_unix.Stdenv.base -> 'a) -> 'a

(** Use a loop someone else started. *)
val within : Eio_unix.Stdenv.base -> (unit -> 'a) -> 'a

(** Wait, letting other tests go on. *)
val sleep : float -> unit

(** Try again until it stops raising, for [within] seconds (default 5), then raise the last reason. *)
val eventually : ?within:float -> ?interval:float -> (unit -> 'a) -> 'a

(** A loopback port nothing uses at the moment, and that no connection will be given. *)
val free_port : unit -> int

(** Whether a server could have this port now. *)
val is_free : int -> bool

(** Skips the test if this needs a port or a terminal and opam is building in a sandbox without them. *)
val unless_opam_forbids : (unit -> 'a) -> 'a

(** Whether something listens on this loopback port. *)
val port_open : int -> bool
