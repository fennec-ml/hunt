(** Make a boolean test say why it is false. *)

(** The same condition, noting on the way the part that came out false with what it was given: both sides of a comparison, the
    arguments of a call, the element of a [List.for_all]. *)
val watch : Ppxlib.expression -> Ppxlib.expression

(** The same for a function whose result is a condition, where it is written out. *)
val watch_function : Ppxlib.expression -> Ppxlib.expression
