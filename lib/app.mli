(** The program under test, as HTTP and browser tests meet it: an address, started for them or already there.

    {[
      let () = Hunt.app (Hunt.App.command (fun port -> [ "../bin/server.exe"; "--port"; string_of_int port ]))
    ]}

    Any program will do, in any language. *)

(** When a started program counts as up. *)
type ready =
  | Listening  (** its port accepts connections (the default) *)
  | Answers of string  (** a GET of this path answers, with anything below 500 *)
  | Prints of string  (** this text appeared in its output *)

type t

(** [command argv] starts [argv port] on a free port; the program also finds the port in [PORT]. Everything it
    starts ends with the tests.
    @param at_time what it takes for now, ["2026-12-31T23:59"]; its clock goes on from there, and [advance 3600.] in an HTTP or a
    browser test moves it on. The pages it serves have the same time. For any program that asks the system for the time, whatever
    its language. Its own waits last as long as ever
    @param env more environment, given the port: a database of its own, a test key
    @param endpoints addresses besides the main one, by name, for a program that listens on several ports
    @param https it speaks TLS; any certificate will do
    @param timeout seconds it may take to be ready (default 30) *)
val command :
  ?at_time:string ->
  ?env:(int -> (string * string) list) ->
  ?cwd:string ->
  ?ready:ready ->
  ?endpoints:(int -> (string * string) list) ->
  ?https:bool ->
  ?timeout:float ->
  (int -> string list) ->
  t

(** An app with a folder that takes long to fill, a database with a company in it: filled once, and every test file's instance
    gets a copy of its own to change. A copy costs next to nothing where the file system can share content (APFS, Btrfs, XFS).
    {[
      let () = Hunt.app (Hunt.App.prepared
          (fun dir -> Shop.Seed.write (Filename.concat dir "shop.db"))
          (fun dir -> Hunt.App.command ~env:(fun _ -> [ ("DB", Filename.concat dir "shop.db") ]) (fun port -> ...)))
    ]}
    What fills it closes what it opened. It runs once for each runner; to keep the result from one run to the next, let a dune
    rule make it. *)
val prepared : (string -> unit) -> (string -> t) -> t

(** Something already running: a staging server, a container. *)
val at : ?endpoints:(string * string) list -> string -> t

(** {1 For a harness}

    A tool that starts the app itself (a framework's own test command) hands the address over in the environment;
    it wins over the runner's [~app]. *)

(** [HUNT_URL] *)
val env_url : string

(** [HUNT_ENDPOINTS] *)
val env_endpoints : string

(** [name=url name=url] *)
val encode_endpoints : (string * string) list -> string

(**/**)

(** one that answers *)
type instance

val url : instance -> Url.t
val endpoints : instance -> (string * string) list

(** Whether some app is not on this machine. *)
val elsewhere : bool ref

val decode_endpoints : string -> (string * string) list
val from_environment : unit -> t option
val endpoint : (string * string) list -> string -> (string, string) result
val with_instance : ?timeout:float -> t -> (instance -> 'a) -> 'a

(** How far its time of day is from the real one, in nanoseconds, if it has one of its own. *)
val moved : instance -> int option

val advance : instance -> float -> unit
val is_started : t -> bool
