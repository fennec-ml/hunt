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

(** Whether this host is the machine itself: [localhost], and every name that ends in [.localhost] or [.test]. *)
val is_here : string -> bool

(** [http://localhost:<port>] *)
val local : ?https:bool -> int -> string
