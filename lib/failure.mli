(** Why a browser test failed, as data, and as the text a person (or an agent) can act on without running it again: the steps
    so far, what the page looked like, what it logged, and what usually causes this. *)

(** The status of one step in the executed pipeline. The failed (or, for an error/timeout,
    the in-flight) step is the last one in a {!t.trace}. *)
type step_status =
  | Ok                                              (** completed successfully *)
  | Failed of Backend.Cond.t option * Backend.Diag.t (** the step's condition timed out, with its diagnostic *)
  | Running                                         (** in flight when the test errored / timed out *)

(** One recorded step of a test pipeline. *)
type step = {
  index : int;          (** 1-based position in the pipeline *)
  label : string;       (** e.g. [{|click ".cart .pay"|}] *)
  status : step_status;
  ms : float;           (** wall-clock spent in this step *)
  notes : string list;  (** what happened meanwhile that the test did not do itself: a dialog, say *)
}

(** Why a test did not pass. *)
type kind =
  | Assertion           (** a step's condition failed (the last trace step is [Failed _]) *)
  | Errored of string   (** the body raised a non-assertion exception (its message) *)
  | Timed_out of { seconds : float; slow : string }  (** the test exceeded its budget; [slow] is what to say of a slow machine ({!Limit}) *)

(** A test's failure. *)
type t = {
  trace : step list;    (** executed steps, in order *)
  kind : kind;
  screenshot : string option;  (** path to a PNG captured at the moment of failure, if enabled *)
}

(** The report, without the test's name. Plain ASCII unless [color]. *)
val render : ?color:bool -> t -> string
