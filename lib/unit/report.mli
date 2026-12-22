(** Results for a machine. With [HUNT_REPORT=dir] set, each runner leaves two files there: JUnit XML (every
    CI system reads it) and one JSON object per test and line. A relative folder is the workspace's.

    dune does not re-run a test whose inputs did not change, so a full report wants
    [HUNT_REPORT=reports dune test --force]. *)

type outcome = Passed | Failed of string | Skipped of string
type case = { tier : string; name : string; file : string; line : int; ms : float; outcome : outcome }

(** Keep a result; nothing at all without [HUNT_REPORT]. *)
val add : case -> unit

(** Write what was kept, named after the runner. *)
val write : runner:string -> unit

(** How many tests were skipped, and why, in a few words. *)
val skips : string list -> string

val junit : case list -> string
val jsonl : case list -> string
