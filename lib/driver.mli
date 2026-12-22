(** The steps of a browser test over any {!Backend.S}: the real browser, or a fake one in hunt's own tests. *)

module Make (B : Backend.S) : sig
  include Steps.PAGE

    (** What the steps drive. *)
    val page :
      backend:B.t -> now:(unit -> float) -> ?base_url:string -> ?endpoints:(string * string) list -> timeout:float -> unit -> page

    val backend : page -> B.t

    (** The steps so far, in order. *)
    val trace : page -> Failure.step list

    (** A step's condition did not hold; its trace has the reason. *)
    exception Step_failed
end
