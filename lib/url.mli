(** Addresses. *)

type t = {
  scheme : string;
  host : string;  (** what to connect to *)
  port : int;
  path : string;  (** path and query, [""] when the address has none *)
}

(** Never fails: a missing part gets its usual value. *)
val parse : string -> t

(** [http://host:port] *)
val origin : t -> string

val tls : t -> bool

(** [http://localhost:<port>] *)
val local : ?https:bool -> int -> string
