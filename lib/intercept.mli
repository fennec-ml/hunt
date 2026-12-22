(** Requests of a page that are answered by the test. *)

type t

val none : t

(** The newest one that matches an address answers it. *)
val add : string -> (Stub.request -> Stub.reply) -> t -> t

(** The arguments of [Fetch.enable]. *)
val patterns : t -> (string * Yojson.Safe.t) list

(** What to do about [Fetch.requestPaused]: the command and its arguments. [sleep] is for {!Stub.after}. *)
val decide : t -> sleep:(float -> unit) -> Yojson.Safe.t -> string * (string * Yojson.Safe.t) list
