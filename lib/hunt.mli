(** One tool for every kind of test, from an assertion beside the code to a real browser.

    - {!Unit}: [let%test], [let%test_unit], [let%golden], in the source file they are about.
    - {!Prop}: [let%prop], a property over generated values, there too.
    - {!Http}: [let%http], requests to a running server.
    - {!Browser}: [let%browser], a real Chrome.
    - {!System}: [let%system], whole programs, their processes, files and ports.

    Around them: {!App} says how to start the program under test, {!Stub} stands in for the services it calls, {!Load} asks many
    times at once, {!Clock} is a clock the test moves. {!Websocket} is what {!Http.websocket} opens, {!Stream} what
    {!Http.stream} reads.

    Every wait has a limit, and every limit is for a computer of today. A machine that is slower at the time has as much more:
    see {!Hunt_unit.Slowness}.

    One stanza wires a library's own tests, and one of the same shape a folder of tests against the running program:
    {v
    ; src/dune
    (library
     (name shop)
     (inline_tests)
     (preprocess (pps hunt.ppx)))

    ; test/dune
    (library
     (name shop_tests)
     (libraries hunt)
     (inline_tests (deps ../bin/server.exe))
     (preprocess (pps hunt.ppx)))
    v}
    {[
      (* test/app.ml *)
      let () = Hunt.app (Hunt.App.command (fun port -> [ "../bin/server.exe"; "--port"; string_of_int port ]))

      (* test/login_test.ml *)
      open Hunt.Http
      let%http "the front page is there" = fun () -> get "/" ~expect:[ status 200; is_html ]
    ]}
    [dune test] builds and runs all of it. Tests vanish from a release build. *)

module Unit = Hunt_unit
module Prop = Hunt_prop
module Http = Http
module Browser = Browser
module System = System
module App = App
module Websocket = Websocket
module Stream = Stream
module Stub = Stub
module Load = Load
module Clock = Clock

(** What the HTTP and browser tests of this runner go to. Each test file gets an instance of its own, so files run side by
    side and cannot disturb each other; the tests of one file run in order against the same instance. An address in
    [HUNT_URL] is used instead. *)
val app : App.t -> unit

(** {1 A runner of your own}

    For a program rather than a library's generated runner: its own tests, and the HTTP, browser and system tests of the
    libraries linked into it whole ([(link_flags (-linkall))]). With [~libraries:true] their inline tests too, if the
    library has no [(inline_tests)]: one runner to link and start instead of one for each. *)

(** Run every test and exit: 0 all passed, 1 something failed, 2 a wrong command line, 3 nothing matched. [--help] lists the
    options. *)
val main : ?app:App.t -> ?libraries:bool -> unit -> 'a

(** {!main}, returning the exit code. *)
val run : ?app:App.t -> ?libraries:bool -> unit -> int

(**/**)

(* for hunt's own tests *)
module Private : sig
  module Backend = Backend
  module Driver = Driver
  module Failure = Failure
  module Reporter = Reporter
end
