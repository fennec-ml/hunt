(** More processes of this very program, to share a long run of tests. Processes rather than domains: tests may keep state of
    their own, and nobody has promised that the code they test can run beside itself. *)

type team

(** False in a worker, in a host that loads runners into itself, and in a browser. *)
val can_have_some : unit -> bool

(** How many pieces a queue can hold. *)
val max_work : int

(** Work to share out, each piece a number; nobody works on it yet. *)
val start : int list -> team

(** The next piece, for this process; [None] when all are taken. *)
val next : team -> int option

val hire : team -> unit

(** Wait for everyone: what they reported (of the type {!work} was given), and how those ended that did not end well. *)
val finish : team -> 'result list * string list

(** In a worker, do this and return true; elsewhere do nothing. A result must hold plain data only. *)
val work : (next:(unit -> int option) -> report:('result -> unit) -> unit) -> bool
