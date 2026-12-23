(** How something holds up when many ask at once.

    {[
      let%http "the front page under load" = fun () ->
        load ~clients:50 ~calls:5000 (fun () -> get "/" ~expect:[ status 200 ])
        |> Load.expect ~p99:20. ~per_second:2000.
    ]}

    {!Http.load} gives each client a session and a connection of its own; {!run} takes any function. One
    process generates the load, on one core: it finds a slow page or a lock everyone waits for, not the limits
    of a server faster than itself. *)

type t = {
  calls : int;
  errors : int;
  first_error : string option;
  seconds : float;
  per_second : float;
  p50 : float;  (** milliseconds *)
  p95 : float;
  p99 : float;
  slowest : float;
}

(** Call [f] from [clients] fibers (default 10), [calls] times in all (default 1000) or for [seconds]. A call that
    raises counts as an error. [client] wraps each fiber's work, to give it something of its own. *)
val run : ?clients:int -> ?calls:int -> ?seconds:float -> ?client:((unit -> unit) -> unit) -> (unit -> unit) -> t

(** Fail unless the limits hold: percentiles in milliseconds, a rate, and at most [errors] failures (default 0). They are for a
    computer of today, and as much wider on a slower one. What else runs beside the test takes its part, so leave room. *)
val expect : ?p50:float -> ?p95:float -> ?p99:float -> ?per_second:float -> ?errors:int -> t -> unit

val to_string : t -> string
