(** Inline tests: beside the code they check, run by [dune test], gone from a release build.

    {[
      let%test "addition" = 1 + 1 = 2
      let%test_unit "decodes" = check_eq "text" ~expected:"a b" ~got:(decode "a%20b")
      let%golden "a receipt" = Receipt.to_string sample
    ]}

    One stanza wires a library: [(inline_tests)] and [(preprocess (pps hunt.ppx))]. A [let%test] that is
    false quotes its own source and shows both sides of the comparison that failed, so it needs no message.

    What only tests use leaves a release build with them:
    {[
      let%fixture sample = { id = 7; items = [ "apple" ] }
      type%fixture receipt = { of_ : order; paid : bool }
      module%fixture Orders = Store.Make (Memory)
    ]} *)

(** {1 Checks, for a [let%test_unit]} *)

(** [check what cond] fails with [what] unless [cond] holds. *)
val check : string -> bool -> unit

(** Fails with a diff unless the two are equal. [show] prints a value ({!Show.value} otherwise, which knows
    shapes but not types); [equal] replaces [(=)]. *)
val check_eq : ?show:('a -> string) -> ?equal:('a -> 'a -> bool) -> string -> expected:'a -> got:'a -> unit

(** [check_raises what expected f] fails unless [f ()] raises an exception [expected] accepts. *)
val check_raises : string -> (exn -> bool) -> (unit -> 'a) -> unit

(** The exception it raises, if any. A condition can compare it, and a failure shows what was raised instead:
    {[ let%test "an empty list has no head" = raised (fun () -> List.hd []) = Some (Failure "hd") ]} *)
val raised : (unit -> 'a) -> exn option

(** Fail with this message. *)
val fail : string -> 'a

(** Leave this test out, here: [if not (Sys.file_exists "/usr/bin/git") then skip "needs git"]. The run says how many were
    skipped, and why. Any kind of test can. *)
val skip : string -> 'a

(** How long this takes, in milliseconds as on a computer of today: the median of so many [runs] (default 9), after one that does
    not count. The time that it waited for a CPU which other programs had is left out, and on a slower machine it is divided by how
    much slower that is, so that a limit holds everywhere. For something that must stay fast:
    [let%test "a page [budget 1s: many runs]" = median_ms (fun () -> render page) < 2.] *)
val median_ms : ?runs:int -> (unit -> 'a) -> float

(** How many words it allocates, after a first call that does not count. The same number every time, whatever else the machine
    does, so a limit can be close: [let%test "no list on the way" = allocated (fun () -> route table "/orders/7") < 20]. A
    program in bytecode allocates more. *)
val allocated : (unit -> 'a) -> int

(** {1 Around a test}

    Whatever the machine is set to, a test runs in UTC, as a server does. [HUNT_TZ=Europe/Berlin] chooses another zone for a run,
    [with_env [ ("TZ", ...) ]] for a test. *)

(** Seconds since 1970, to compare with: [time "2026-12-15"], [time "2026-12-15T09:30"], [time "2026-12-15T09:30:00+01:00"]; UTC
    unless it says otherwise. *)
val time : string -> float

(** Run it at that time, for whatever asks for the time of day ([Unix.gettimeofday], [Ptime_clock], C); the clock goes on from
    there.
    {[ let%test "due today" = at_time "2026-12-31T23:59" (fun () -> Invoice.is_due invoice) ]}
    [HUNT_NOW=2027-03-01 dune test --force] runs everything on another day: it finds the test that only passes this year. *)
val at_time : string -> (unit -> 'a) -> 'a

include module type of Surroundings

exception Check_failed of string
exception Skipped of string

(** Raised in a test that has not ended when its time is over: 30 seconds, or a hundred times its budget. It fails then, whatever it
    does with this, and the other tests go on. *)
exception Endless of string

(** Reading rendered text: {!Text.contains}, {!Text.count_of}, … *)
include module type of Text

(** {1 Without the ppx} *)

(** Register a test by hand; it fails when it returns [false]. *)
val test : string -> (unit -> bool) -> unit

(** Register a test that fails when it raises. *)
val test_unit : string -> (unit -> unit) -> unit

(** {1 Running} *)

(** Run this program's own tests and return its exit code: [0] all passed, [1] something failed, [3] a
    [--grep] matched nothing.

    A program runs only the tests it registered itself; those of the libraries it links belong to their own
    runners, unless [libraries] asks for them: then this is also the runner of every library linked whole that has no
    [(inline_tests)] of its own, each test in its library's folder.
    [library] makes it the runner of that library.
    [promote] says that dune compares the [.corrected] files afterwards. *)
val run : ?library:string -> ?libraries:bool -> ?promote:bool -> ?options:Cli.t -> unit -> int

(** {!val-run}, and exit with its code. *)
val main : ?libraries:bool -> unit -> 'a

(** How many tests are registered, everyone's. *)
val count : unit -> int

(** The library whose dune-generated runner this source file is. *)
val inline_library : string -> string option

(** What an exception means to the reader of a failure. *)
val describe : exn -> string

(** {1 The parts every kind of test shares} *)

module Text = Text
module Env = Env
module Term = Term
module Diff = Diff
module Show = Show
module Build = Build
module Source = Source
module Golden = Golden
module Budget = Budget
module Cli = Cli
module Report = Report
module Slots = Slots
module Moment = Moment
module Slowness = Slowness
module Html = Html
module Selector = Selector
module Page = Page

(**/**)

(* how the hunt library joins its tests to this runner: which libraries have some, and a run of them ([None]: nothing to run) *)
type beyond = { libraries : unit -> string list; run : library:string option -> Cli.t -> int option }

val beyond : beyond ref

(* ppx-generated code only *)
type case = { library : string; name : string; file : string; line : int; budget : float }

val by_hand : string -> case

module Ppx : sig
  val test : case -> (unit -> bool) -> unit
  val test_unit : case -> (unit -> unit) -> unit
  val golden : case -> Source.span -> string option -> (unit -> string) -> unit

  (* what to say of the running test when it had to be stopped, else "" *)
  val said : unit -> string
  include module type of Watch
end
