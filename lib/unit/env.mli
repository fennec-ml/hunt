(** Environment variables, read one way everywhere: an empty value counts as unset. *)

val get : string -> string option

(** Set, and neither [0] nor [false]. *)
val on : string -> bool
