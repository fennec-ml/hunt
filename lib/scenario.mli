(** The tests that run against a whole program, whatever their kind. Each registers when its module starts;
    {!Run} runs them. *)

type world = { env : Eio_unix.Stdenv.base; sw : Eio.Switch.t;  (** the whole run *) options : Hunt_unit.Cli.t }

type t = {
  tier : string;
  case : Hunt_unit.case;
  manual : bool;
  app : App.t option;  (** its own, before the runner's *)
  needs_app : bool;
  warm : (world -> int -> unit) option;  (** its tier's: get ready for this many tests, while the first app starts *)
  run : world -> App.instance option -> Reporter.section -> unit;  (** reports its results; does not raise *)
}

val add :
  tier:string -> ?manual:bool -> ?app:App.t -> ?needs_app:bool -> ?warm:(world -> int -> unit) -> Hunt_unit.case ->
  (world -> App.instance option -> Reporter.section -> unit) -> unit

val all : unit -> t list

(** The case of a test registered without the ppx. *)
val by_hand : string -> Hunt_unit.case

(** The test ran past its budget, in seconds. *)
exception Too_long of float

(** Run within the budget in the test's name, else [default] seconds. *)
val limited : world -> Hunt_unit.case -> default:float -> (unit -> unit) -> unit

(** {!Hunt_unit.describe}, and what {!limited} raises. *)
val explain : exn -> string
