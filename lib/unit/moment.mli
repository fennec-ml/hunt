(** The time of day, and a test at another one. *)

(** Seconds since 1970: [time "2026-12-15"], [time "2026-12-15T09:30"], [time "2026-12-15T09:30:00+01:00"]; UTC unless it says
    otherwise. *)
val time : string -> float

(** Run it at that time; the clock goes on from there. *)
val at_time : string -> (unit -> 'a) -> 'a

(** [HUNT_NOW]: what the whole run takes for today. *)
val from_environment : float option Lazy.t

(** Be there from now on. *)
val start : unit -> unit

(** How far a clock is from the real one that shows this now, in nanoseconds. *)
val offset_to : float -> int
