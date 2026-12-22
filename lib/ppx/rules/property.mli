(** [let%prop]: the argument types choose the generator and the printer. *)

(** The body of the test: run the property. *)
val run : Case.t -> Ppxlib.expression
