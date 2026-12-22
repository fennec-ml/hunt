(** WebSocket messages as bytes (RFC 6455), whichever way they travel. *)

type message =
  | Text of string
  | Binary of string
  | Close of int * string  (** the code and the reason; 1005 when the peer gave no code *)
  | Ping of string
  | Pong of string

(** The other side broke the protocol. *)
exception Broken of string

(** One message in one frame. A client masks what it sends; a server must not. *)
val encode : masked:bool -> message -> string

(** The next message, its fragments joined. [take n] is the next [n] bytes. [masked] is what the peer's frames have to be. A
    ping between two fragments goes to [control]. *)
val read : take:(int -> string) -> masked:bool -> control:(message -> unit) -> message

(** The [Sec-WebSocket-Accept] that answers this [Sec-WebSocket-Key]. *)
val accept : string -> string

(** {1 The client's connection} *)

(** Connect and shake hands: the server's answer, and the connection to write to and read from. Fails with the answer when the
    server declines. *)
val open_ :
  sw:Eio.Switch.t -> net:_ Eio.Net.t -> ?headers:(string * string) list -> ?protocols:string list -> Url.t ->
  Http_client.response * Eio.Flow.sink_ty Eio.Resource.t * Eio.Buf_read.t

val write : _ Eio.Flow.sink -> message -> unit
