(** The cookies of an HTTP client: each until its time is up. *)

type t

val empty : t

(** What a response sets, by name. *)
val set_by : (string * string) list -> (string * string) list

(** After a response with these headers, at this time (seconds since 1970): what it sets, without what it takes back. *)
val after : now:float -> (string * string) list -> t -> t

(** Those that still hold, by name. *)
val at : now:float -> t -> (string * string) list
