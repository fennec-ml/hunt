(** Inline tests: beside the code they check, run by [dune test], gone from a release build.

    {[
      let%test "addition" = 1 + 1 = 2
      let%test_unit "decodes" = check_eq "text" ~expected:"a b" ~got:(decode "a%20b")
      let%golden "a receipt" = Receipt.to_string sample
    ]}

    One stanza wires a library: [(inline_tests)] and [(preprocess (pps hunt.ppx))]. A [let%test] that is
    false quotes its own source and shows both sides of the comparison that failed, so it needs no message. *)

(** {1 Checks, for a [let%test_unit]} *)

(** [check what cond] fails with [what] unless [cond] holds. *)
val check : string -> bool -> unit

(** Fails with a diff unless the two are equal. [show] prints a value ({!Show.value} otherwise, which knows
    shapes but not types); [equal] replaces [(=)]. *)
val check_eq : ?show:('a -> string) -> ?equal:('a -> 'a -> bool) -> string -> expected:'a -> got:'a -> unit

(** [check_raises what expected f] fails unless [f ()] raises an exception [expected] accepts. *)
val check_raises : string -> (exn -> bool) -> (unit -> 'a) -> unit

(** Fail with this message. *)
val fail : string -> 'a

exception Check_failed of string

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
  val leaf : Source.span -> bool -> bool
  val compare : Source.span -> ('a -> 'b -> bool) -> 'a -> 'b -> bool
end
