(** A screenshot against the one kept next to the test, see {!Driver.PAGE.expect_screenshot}. *)

(** [take] a picture and compare it with [screenshots/<name>.<system>.png]; [differ] gives the share of pixels that differ and
    a picture of them. An error is the message of the failure. *)
val judge :
  name:string -> tolerance:float -> take:(unit -> (string, string) result) -> differ:(string -> string -> (float * string, string) result) ->
  (unit, string) result
