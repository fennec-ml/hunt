(** What a test says when it fails; {!Hunt_unit} tells of each. *)

exception Check_failed of string

val fail : string -> 'a
val check : string -> bool -> unit
val check_eq : ?show:('a -> string) -> ?equal:('a -> 'a -> bool) -> string -> expected:'a -> got:'a -> unit
val check_raises : string -> (exn -> bool) -> (unit -> 'a) -> unit
val raised : (unit -> 'a) -> exn option

exception Skipped of string

val skip : string -> 'a

(** Raised in a test that is over its limit ({!Alarm}), and what to say of it. Whoever tries one value after the other lets it pass, and
    may add the value. *)
exception Endless of string

val median_ms : ?runs:int -> (unit -> 'a) -> float
val allocated : (unit -> 'a) -> int
val describe : exn -> string
