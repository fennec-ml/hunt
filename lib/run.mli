(** Runs the scenarios, as part of {!Hunt_unit.run}: files with an app of their own side by side, the rest in turn. *)

(** What HTTP and browser tests run against, unless they or the environment say otherwise. *)
val app : App.t -> unit

val run : ?app:App.t -> ?libraries:bool -> unit -> int
val main : ?app:App.t -> ?libraries:bool -> unit -> 'a
