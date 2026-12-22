(** One request, one whole response. *)

type response = { status : int; headers : (string * string) list; body : string }

(** A header's value; its name in any case. *)
val find : string -> (string * string) list -> string option

val mentions : string -> string -> (string * string) list -> bool

(** Connect, ask, read, close. TLS for an https address, accepting any certificate: the server is the one under
    test. *)
val request :
  net:_ Eio.Net.t -> Url.t -> meth:string -> path:string -> ?headers:(string * string) list -> ?body:string -> unit -> response

(** Whether anything accepts connections there. *)
val reachable : net:_ Eio.Net.t -> Url.t -> bool

(** {1 Several requests over one connection} *)

type kept

val keep : sw:Eio.Switch.t -> net:_ Eio.Net.t -> Url.t -> kept

(** The response, and whether the connection can take another request. *)
val send_kept : kept -> meth:string -> path:string -> headers:(string * string) list -> body:string -> response * bool
