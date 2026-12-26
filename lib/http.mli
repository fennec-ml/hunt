(** Write HTTP tests: requests to a running server, and what must be true of its answers.

    {[
      open Hunt.Http

      let%http "accounts" = fun () ->
        check "a wrong password is refused" (fun () ->
            post "/login" ~form:[ ("name", "ada"); ("password", "nope") ] ~expect:[ status 401 ]);
        check "a login lasts" (fun () ->
            post "/login" ~form:[ ("name", "ada"); ("password", "right") ] ~expect:[ redirect_to "/home" ];
            get "/home" ~expect:[ status 200; body_contains "Hello, Ada" ])
    ]}

    Each request is asked once and judged once: no retries, so a flaky answer shows. Each {!check} starts with no
    cookies and keeps those it is given, as a browser session would. The server is the runner's app, see {!App}. *)

type response = Http_client.response = { status : int; headers : (string * string) list; body : string }

(** Raises [Failure] with the reason when it does not hold. *)
type assertion = response -> unit

(** {1 Tests} *)

(** One test case: a session of its own. A suite without any is one test itself. *)
val check : string -> (unit -> unit) -> unit

(** Register a suite without the ppx, against an app of its own if given. *)
val suite : ?app:App.t -> string -> (unit -> unit) -> unit

(** {1 Who is asking}

    Every request comes from a client: its cookies, and what all its requests have in common. A test starts with one that has
    none; for a second user, or a header every request needs, make another.
    {[
      let ada = client () and api = client ~endpoint:"api" ~headers:[ bearer token ] () in
      as_ ada (fun () -> submit "/login" [ ("name", "ada"); ("password", "right") ]);
      as_ api (fun () -> get "/orders" ~expect:[ json_length "" 0 ]);
      as_ ada (fun () -> get "/home" ~expect:[ html_text "h1" "Hello, Ada" ])
    ]} *)

type client

(** [at] is another server than the app. With it requests work anywhere, in a system or a unit test too:
    [as_ (client ~at:"http://localhost:4000" ()) (fun () -> get "/health" ~expect:[ status 200 ])]. What is not given is as for the client
    that is asking now, but for its cookies. *)
val client : ?at:string -> ?endpoint:string -> ?host:string -> ?headers:(string * string) list -> unit -> client

val as_ : client -> (unit -> 'a) -> 'a

(** The app's clock goes on by so many seconds, for all that the tests of this file still ask: [advance 3600.] and the login has
    run out. For an app started with [~at_time] ({!App.command}). *)
val advance : float -> unit

(** {1 Requests}

    A path goes to the app; a whole address, [http://…], goes there. [endpoint] names another address of an app that has
    several. [host] changes the Host header only, for a server that serves several names.

    A request has at most one of [body], [form], [json] and [multipart]; the last three set its content type.
    [follow] goes where a redirect leads, up to 10 times. A request may take [timeout] seconds (default 10). *)

(** One part of a multipart body: a field, or a file. *)
type part

val field : string -> string -> part
val file : name:string -> filename:string -> ?content_type:string -> string -> part

val get :
  ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?query:(string * string) list -> ?follow:bool ->
  ?timeout:float -> ?expect:assertion list -> string -> unit

val post :
  ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?body:string -> ?query:(string * string) list ->
  ?form:(string * string) list -> ?json:Yojson.Safe.t -> ?multipart:part list -> ?follow:bool -> ?timeout:float ->
  ?expect:assertion list -> string -> unit

val put :
  ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?body:string -> ?query:(string * string) list ->
  ?form:(string * string) list -> ?json:Yojson.Safe.t -> ?multipart:part list -> ?follow:bool -> ?timeout:float ->
  ?expect:assertion list -> string -> unit

val patch :
  ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?body:string -> ?query:(string * string) list ->
  ?form:(string * string) list -> ?json:Yojson.Safe.t -> ?multipart:part list -> ?follow:bool -> ?timeout:float ->
  ?expect:assertion list -> string -> unit

val delete :
  ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?body:string -> ?query:(string * string) list ->
  ?form:(string * string) list -> ?json:Yojson.Safe.t -> ?multipart:part list -> ?follow:bool -> ?timeout:float ->
  ?expect:assertion list -> string -> unit

val head :
  ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?query:(string * string) list -> ?follow:bool ->
  ?timeout:float -> ?expect:assertion list -> string -> unit

val options :
  ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?query:(string * string) list -> ?follow:bool ->
  ?timeout:float -> ?expect:assertion list -> string -> unit

(** {2 Forms} *)

(** Fill in and send the form on a page, as a browser would: open [page], take the form that has these fields (or the
    one that goes to [action], where what follows a "?" may be left out), and send them with its hidden inputs, CSRF token
    included, to where it goes, with the page as the [Referer]. If several forms have the fields, it is the one that goes
    back to the page; if none does, name the [action].
    {[ submit "/login" [ ("name", "ada"); ("password", "right") ] ~expect:[ redirect_to "/home" ] ]} *)
val submit :
  ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?action:string -> ?files:part list -> ?follow:bool ->
  ?timeout:float -> ?expect:assertion list -> string -> (string * string) list -> unit

(** The value of a hidden input on the last page, for a request {!submit} does not cover. *)
val hidden : string -> string

val hidden_opt : string -> string option

(** {2 Headers to send} *)

val basic_auth : string -> string -> string * string
val bearer : string -> string * string

(** {1 What must be true}

    {2 Status} *)

val status : int -> assertion
val status_not : int -> assertion
val status_2xx : assertion
val status_3xx : assertion
val status_4xx : assertion
val status_5xx : assertion

(** A 3xx whose [Location] contains this. *)
val redirect_to : string -> assertion

(** {2 Body} *)

val body_is : string -> assertion
val body_contains : string -> assertion
val body_not_contains : string -> assertion

(** Perl syntax. *)
val body_matches : string -> assertion

val body_empty : assertion
val body_not_empty : assertion
val body_length : int -> assertion
val min_body_length : int -> assertion

(** The same as in this file, next to the test: for an answer too long to write out. [HUNT_UPDATE=1] accepts what comes. *)
val body_golden : string -> assertion

(** {2 HTML}

    What a page holds, by selector rather than by its markup: CSS, [text=Sign in], [label=Email], [li:has-text("Ada") a], and the
    rest of {!Browser}'s language, but for what only a browser knows ([:hover]). *)

val html_has : string -> assertion
val html_has_no : string -> assertion

(** [html_text ".total" "12.50"]: an element that matches says this, somewhere in its text. *)
val html_text : string -> string -> assertion

val html_count : string -> int -> assertion

(** [html_attr "link[rel=canonical]" "href" "/beds"] *)
val html_attr : string -> string -> string -> assertion

(** {2 Headers and cookies} *)

val header_is : string -> string -> assertion
val header_contains : string -> string -> assertion
val has_header : string -> assertion
val no_header : string -> assertion
val content_type : string -> assertion
val is_json : assertion
val is_html : assertion

(** The response sets this cookie. *)
val has_cookie : string -> assertion

val no_cookie : string -> assertion

(** {2 JSON}

    A path is keys and positions with dots: ["items.0.name"]; [""] is the whole body. *)

(** Equal, in whatever order the keys are. *)
val json_is : string -> Yojson.Safe.t -> assertion

(** Equal as text: ["42"] is the number and the string. *)
val json_path_is : string -> string -> assertion

val json_path_contains : string -> string -> assertion
val json_path_matches : string -> string -> assertion
val json_has : string -> assertion
val json_length : string -> int -> assertion
val json_is_string : string -> assertion
val json_is_number : string -> assertion
val json_is_bool : string -> assertion
val json_is_null : string -> assertion
val json_is_array : string -> assertion
val json_is_uuid : string -> assertion
val json_is_datetime : string -> assertion

(** {2 Anything else} *)

(** The request took at most this many milliseconds, on a computer of today: a slower one has as much more. *)
val max_elapsed : float -> assertion

val expect : (response -> unit) -> assertion

(** {1 The last response} *)

val response : unit -> response
val response_status : unit -> int
val response_body : unit -> string
val elapsed_ms : unit -> float
val header : string -> string
val header_opt : string -> string option
val json : unit -> Yojson.Safe.t

(** The value at a path, as text. *)
val json_path : string -> string

val json_field : string -> string

(** {2 Of a page}

    The same selectors, to go on with what they find: [get (Option.get (read_attr "a.next" "href"))]. *)

(** The text of the first element. *)
val read_text : string -> string

(** The text of each. *)
val read_texts : string -> string list

val read_attr : string -> string -> string option
val read_attrs : string -> string -> string list
val read_count : string -> int

(** {2 Cookies} *)

(** A cookie this client holds. *)
val cookie : string -> string

val cookie_opt : string -> string option

include module type of Hunt_unit.Text

(** {1 WebSockets} *)

(** Open a WebSocket on a path of the app (or a whole [ws://…] address), with this session's cookies, for as long as the function
    runs. [protocols] are the subprotocols to offer. A server that refuses fails the test with its answer. *)
val websocket :
  ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?protocols:string list -> string -> (Websocket.t -> 'a) -> 'a

(** {1 Answers that go on} *)

(** Ask, and read the answer while the server still writes it: server-sent events, a stream of lines. See {!Stream}. It is a [GET],
    or a [POST] if it has a body; the status must be 2xx unless [expect] says otherwise. *)
val stream :
  ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?json:Yojson.Safe.t -> ?form:(string * string) list -> ?body:string ->
  ?meth:string -> ?expect:assertion list -> string -> (Stream.t -> 'a) -> 'a

(** {1 Time and load} *)

(** Try again until it stops raising, for [within] seconds (default 5): for what the server does later, a job or a
    delivery. *)
val eventually : ?within:float -> ?interval:float -> (unit -> 'a) -> 'a

(** {!Load.run} where each client has a session and keeps its connection. The result is printed with the test. *)
val load : ?clients:int -> ?calls:int -> ?seconds:float -> (unit -> unit) -> Load.t

(** {1 What the server sends} *)

(** A receiver for as long as the function runs, and what it received: [Stub.http], for a single test.
    {[
      let deliveries = sink (fun ~url ~received ->
          post "/webhooks" ~json:(`Assoc [ ("url", `String url) ]);
          post "/orders" ~json:order;
          eventually (fun () -> if received () = [] then failwith "no delivery"))
    ]} *)
val sink : (url:string -> received:(unit -> Stub.request list) -> unit) -> Stub.request list

(**/**)

module Ppx : sig
  val suite : Hunt_unit.case -> (unit -> unit) -> unit
end

(** Requests in there go to this app: for a test of another kind. *)
val beside : Scenario.world -> App.instance option -> (unit -> 'a) -> 'a
