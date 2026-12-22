(** The client's side of a WebSocket, for a server that talks back.

    {[
      open Hunt.Http

      let%http "a message reaches everyone in the room" = fun () ->
        websocket "/rooms/1" (fun ada ->
            websocket "/rooms/1" (fun bob ->
                Hunt.Websocket.send ada "hello";
                Hunt.Unit.check_eq "bob" ~expected:"hello" ~got:(Hunt.Websocket.receive bob)))
    ]}

    Opened with {!Http.websocket}, which sends the session's cookies. Pings are answered as they come. A server that breaks the
    protocol, a wrong accept key or a masked frame, fails the test. *)

type t

val send : ?binary:bool -> t -> string -> unit

(** The next message, text or binary. Fails when none arrives [within] seconds (default 5), or when the server closed. *)
val receive : ?within:float -> t -> string

(** Nothing arrives for this many seconds (default 0.1). *)
val quiet : ?during:float -> t -> unit

(** Wait for the server to close, passing over messages still to come: its code and reason. A connection that just ends is
    code 1006, as in a browser. *)
val closed : ?within:float -> t -> int * string

(** Say goodbye; code 1000 by default. *)
val close : ?code:int -> ?reason:string -> t -> unit

(** The subprotocol the server chose. *)
val protocol : t -> string option

(** {1 In an event loop of your own} *)

(** Connect to [ws://…] or [wss://…]. [protocols] are the ones to offer. *)
val connect : sw:Eio.Switch.t -> net:_ Eio.Net.t -> ?headers:(string * string) list -> ?protocols:string list -> string -> t
