(** The tests this program has. *)

type case = { library : string; name : string; file : string; line : int; budget : float (** 0: the usual one *) }
type entry = { case : case; body : unit -> unit (** raises to fail *) }

(** The last one first. *)
val registered : entry list ref

val add : case -> (unit -> unit) -> unit
val count : unit -> int

(** The case of a test registered without the ppx. *)
val by_hand : string -> case

val test : string -> (unit -> bool) -> unit
val test_unit : string -> (unit -> unit) -> unit
