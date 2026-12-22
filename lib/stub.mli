(** Stand-ins for the services your program talks to: a payment API, a webhook receiver, a mail server.

    A stub listens on a loopback port from the moment it is made, so its address can go into the app's
    environment. It records what it receives and answers what you say.
    {[
      (* test/app.ml *)
      let () = Hunt.app (Hunt.App.command (fun _ -> [ "../bin/shop.exe" ])
          ~env:(fun _ -> [ ("PAYMENTS_URL", Hunt.Stub.url Services.payments) ]))

      (* test/services.ml *)
      let payments = Hunt.Stub.http () ~handler:(fun r ->
          match r.path with
          | "/charges" -> Hunt.Stub.json ~status:201 (`Assoc [ ("id", `String "ch_1") ])
          | _ -> Hunt.Stub.reply ~status:404 "")

      (* test/checkout_test.ml *)
      let%http "an order charges once" = fun () ->
        post "/orders" ~json:order ~expect:[ status 201 ];
        match Hunt.Stub.await Services.payments 1 with
        | [ charge ] -> assert (charge.path = "/charges")
        | more -> failwith (string_of_int (List.length more))
    ]} *)

(** A running stub that receives ['a]. *)
type 'a t

(** {1 HTTP} *)

(** Header names are as the client wrote them. *)
type request = { meth : string; path : string; query : (string * string) list; headers : (string * string) list; body : string }

type reply

(** Answer everything with [handler] (default: [200 ok]). The handler runs on a thread of its own, one per
    connection. [port] is for a client that cannot be told an address; any free one otherwise. *)
val http : ?port:int -> ?handler:(request -> reply) -> unit -> request t

val reply : ?status:int -> ?headers:(string * string) list -> string -> reply
val json : ?status:int -> Yojson.Safe.t -> reply

(** An answer in pieces, [every] so many seconds (default 0): a service that streams.
    [stream ~headers:[ ("Content-Type", "text/event-stream") ] [ "data: one\n\n"; "data: two\n\n" ]] *)
val stream : ?status:int -> ?headers:(string * string) list -> ?every:float -> string list -> reply

(** Close the connection without an answer. *)
val hang_up : reply

(** Only for [Browser.intercept]: let the request go where it was going. So a test can count requests, refuse only the second one,
    or make a real answer slow: [after 0.5 pass]. *)
val pass : reply

(** Take this many seconds first. *)
val after : float -> reply -> reply

(** {1 WebSockets} *)

(** A WebSocket server, on any path. Each connection hears [greeting] first; [handler] answers a message with any number of them
    (default: none). [received] is what clients sent. *)
val websocket : ?port:int -> ?greeting:string list -> ?handler:(string -> string list) -> unit -> string t

(** {1 Mail} *)

type attachment = { filename : string; content_type : string; data : string }

(** As its reader sees it: decoded, with the text and the HTML apart, either [""] when the mail has none. [body] is as it was
    sent. The link in a mail: [Hunt_unit.Page.attr "link^=Confirm" "href" mail.html]. *)
type mail = {
  from : string;
  recipients : string list;
  subject : string;
  text : string;
  html : string;
  attachments : attachment list;
  headers : (string * string) list;
  body : string;
}

(** An SMTP server that takes everything, whatever the login. *)
val smtp : unit -> mail t

(** {1 Any stub} *)

(** [http://127.0.0.1:<port>], [ws://127.0.0.1:<port>], [smtp://127.0.0.1:<port>] *)
val url : _ t -> string

val port : _ t -> int

(** What arrived so far, oldest first. *)
val received : 'a t -> 'a list

(** Wait until [n] have arrived, [within] seconds (default 5), and return them all. *)
val await : ?within:float -> 'a t -> int -> 'a list

(** Forget what arrived. *)
val clear : _ t -> unit

(** Stop listening. A stub otherwise lives as long as the program. *)
val close : _ t -> unit

(**/**)

(** Seconds to wait, then what to do. *)
val parts : reply -> float * [ `Answer of int * (string * string) list * string | `Hang_up | `Pass ]

val request : meth:string -> target:string -> headers:(string * string) list -> body:string -> request
