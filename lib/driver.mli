(** The steps of a browser test over any {!Backend.S}: the real browser, or a fake one in hunt's own tests. *)

module Make (B : Backend.S) : sig
  include Steps.PAGE

    (** What the steps drive. [trace] will have the steps, the last first; [app_clock] is the app's, which its pages share; [prepare] is done to it, and to every page that comes
        of it; [pictures] is the folder {!picture} writes to. *)
    val page :
      ?trace:Failure.step list ref -> backend:B.t -> now:(unit -> float) -> ?base_url:string -> ?endpoints:(string * string) list ->
      ?pictures:string -> ?app_clock:Backend.app_clock -> ?prepare:(page -> page) -> timeout:float -> unit -> page

    val backend : page -> B.t

    (** The steps so far, in order. *)
    val trace : page -> Failure.step list

    (** A step's condition did not hold; its trace has the reason. *)
    exception Step_failed
end
